use std::fmt::Write as _;
use std::future::Future;
use std::sync::{OnceLock, mpsc};
use std::time::Duration;

use lean_ffi::{LeanBorrowed, LeanExternalClass, LeanIOResult, LeanOwned, raw::lean_box};
use serde::Deserialize;
use serde_json::{Map, Value};
use sqlx::postgres::types::PgInterval;
use sqlx::postgres::{PgArguments, PgPoolOptions, PgRow, PgTypeInfo};
use sqlx::types::Json;
use sqlx::types::chrono::{DateTime, NaiveDate, NaiveDateTime, NaiveTime, Utc};
use sqlx::{Column, Encode, Executor, PgPool, Postgres, Row, Transaction, Type, TypeInfo, ValueRef};
use tokio::sync::{mpsc as tokio_mpsc, oneshot};

static RUNTIME: OnceLock<tokio::runtime::Runtime> = OnceLock::new();
static POOL_CLASS: OnceLock<LeanExternalClass> = OnceLock::new();
static TX_CLASS: OnceLock<LeanExternalClass> = OnceLock::new();

fn pool_class() -> &'static LeanExternalClass {
    POOL_CLASS.get_or_init(LeanExternalClass::register::<PgPool>)
}

fn tx_class() -> &'static LeanExternalClass {
    TX_CLASS.get_or_init(LeanExternalClass::register::<TxHandle>)
}

fn get_runtime() -> Result<&'static tokio::runtime::Runtime, String> {
    if let Some(rt) = RUNTIME.get() {
        return Ok(rt);
    }
    let built = tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .build()
        .map_err(|e| format!("Failed to build Tokio runtime: {e}"))?;
    let _ = RUNTIME.set(built);
    RUNTIME
        .get()
        .ok_or_else(|| "Failed to access initialized Tokio runtime".to_string())
}

fn block_on_sqlx<F, T>(fut: F) -> Result<T, String>
where
    F: Future<Output = T> + Send + 'static,
    T: Send + 'static,
{
    let rt = get_runtime()?;
    let (tx, rx) = mpsc::sync_channel(1);
    rt.spawn(async move {
        let res = fut.await;
        let _ = tx.send(res);
    });
    rx.recv()
        .map_err(|e| format!("SQLx task failed to return a result: {e}"))
}

#[derive(Deserialize)]
#[serde(tag = "t", content = "v", rename_all = "lowercase")]
enum SqlParam {
    Null,
    Bool(bool),
    Int32(i32),
    Int64(i64),
    Float64(f64),
    Text(String),
    Uuid(String),
    Timestamptz(String),
    Jsonb(Value),
}

struct UntypedNull;

impl Type<Postgres> for UntypedNull {
    fn type_info() -> PgTypeInfo {
        PgTypeInfo::with_name("unknown")
    }
}

impl<'q> Encode<'q, Postgres> for UntypedNull {
    fn encode_by_ref(
        &self,
        _buf: &mut sqlx::postgres::PgArgumentBuffer,
    ) -> Result<sqlx::encode::IsNull, sqlx::error::BoxDynError> {
        Ok(sqlx::encode::IsNull::Yes)
    }
}

fn parse_params(params_json: &str) -> Result<Vec<SqlParam>, String> {
    serde_json::from_str(params_json)
        .map_err(|e| format!("Failed to parse SQL parameters JSON: {e}"))
}

fn bind_params<'q>(
    mut query: sqlx::query::Query<'q, Postgres, PgArguments>,
    params: Vec<SqlParam>,
) -> Result<sqlx::query::Query<'q, Postgres, PgArguments>, String> {
    for param in params {
        query = match param {
            SqlParam::Null => query.bind(UntypedNull),
            SqlParam::Bool(b) => query.bind(b),
            SqlParam::Int32(n) => query.bind(n),
            SqlParam::Int64(n) => query.bind(n),
            SqlParam::Float64(f) => query.bind(f),
            SqlParam::Text(s) => query.bind(s),
            SqlParam::Uuid(s) => {
                let u = sqlx::types::Uuid::parse_str(&s)
                    .map_err(|e| format!("Invalid UUID parameter '{s}': {e}"))?;
                query.bind(u)
            }
            SqlParam::Timestamptz(s) => {
                let dt = DateTime::parse_from_rfc3339(&s)
                    .map_err(|e| format!("Invalid RFC3339 timestamptz parameter '{s}': {e}"))?
                    .with_timezone(&Utc);
                query.bind(dt)
            }
            SqlParam::Jsonb(v) => query.bind(Json(v)),
        };
    }
    Ok(query)
}

async fn run_query<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<SqlParam>,
) -> Result<String, String>
where
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let rows = q
        .fetch_all(executor)
        .await
        .map_err(|e| format!("PostgreSQL query failed: {e}"))?;

    let mut json_rows = Vec::with_capacity(rows.len());
    for row in &rows {
        json_rows.push(Value::Object(row_to_json(row)?));
    }

    serde_json::to_string(&json_rows)
        .map_err(|e| format!("Failed to serialize query rows to JSON: {e}"))
}

async fn run_execute<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<SqlParam>,
) -> Result<u64, String>
where
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let res = q
        .execute(executor)
        .await
        .map_err(|e| format!("PostgreSQL execute failed: {e}"))?;
    Ok(res.rows_affected())
}

struct TxHandle {
    sender: tokio_mpsc::UnboundedSender<TxCommand>,
}

enum TxCommand {
    Query {
        sql: String,
        params: Vec<SqlParam>,
        reply: oneshot::Sender<Result<String, String>>,
    },
    Execute {
        sql: String,
        params: Vec<SqlParam>,
        reply: oneshot::Sender<Result<u64, String>>,
    },
    Commit {
        reply: oneshot::Sender<Result<(), String>>,
    },
    Rollback {
        reply: oneshot::Sender<Result<(), String>>,
    },
}

async fn tx_actor(
    mut tx: Transaction<'static, Postgres>,
    mut rx: tokio_mpsc::UnboundedReceiver<TxCommand>,
) {
    while let Some(cmd) = rx.recv().await {
        match cmd {
            TxCommand::Query { sql, params, reply } => {
                let res = run_query(&mut *tx, &sql, params).await;
                let _ = reply.send(res);
            }
            TxCommand::Execute { sql, params, reply } => {
                let res = run_execute(&mut *tx, &sql, params).await;
                let _ = reply.send(res);
            }
            TxCommand::Commit { reply } => {
                let res = tx
                    .commit()
                    .await
                    .map_err(|e| format!("PostgreSQL commit failed: {e}"));
                let _ = reply.send(res);
                return;
            }
            TxCommand::Rollback { reply } => {
                let res = tx
                    .rollback()
                    .await
                    .map_err(|e| format!("PostgreSQL rollback failed: {e}"));
                let _ = reply.send(res);
                return;
            }
        }
    }
    // Channel closed without Commit/Rollback: dropping `tx` rolls back automatically.
}

/// Open a PostgreSQL connection pool and return it as a Lean external object.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_connect(
    database_url: LeanBorrowed<'_>,
    max_connections: u32,
    min_connections: u32,
    acquire_timeout_ms: u64,
    idle_timeout_ms: u64,
) -> LeanIOResult<LeanOwned> {
    let url = database_url.as_str().to_owned();
    let result = block_on_sqlx(async move {
        let mut opts = PgPoolOptions::new()
            .max_connections(max_connections.max(1))
            .min_connections(min_connections);
        if acquire_timeout_ms > 0 {
            opts = opts.acquire_timeout(Duration::from_millis(acquire_timeout_ms));
        }
        if idle_timeout_ms > 0 {
            opts = opts.idle_timeout(Some(Duration::from_millis(idle_timeout_ms)));
        }
        opts.connect(&url)
            .await
            .map_err(|e| format!("Failed to connect to PostgreSQL: {e}"))
    });

    match result {
        Ok(Ok(pool)) => LeanIOResult::ok(LeanOwned::from_external(pool_class(), pool)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Close a PostgreSQL connection pool.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_pool_close(pool: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    match block_on_sqlx(async move { pool.close().await }) {
        Ok(()) => LeanIOResult::ok(unsafe { LeanOwned::from_raw(lean_box(0)) }),
        Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL query against a pool and return rows as JSON.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_query(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params_json: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match parse_params(params_json.as_str()) {
        Ok(p) => p,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    match block_on_sqlx(async move { run_query(&pool, &sql_str, params).await }) {
        Ok(Ok(json)) => LeanIOResult::ok(LeanOwned::from_str(&json)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL statement against a pool and return affected row count.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_execute(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params_json: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match parse_params(params_json.as_str()) {
        Ok(p) => p,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    match block_on_sqlx(async move { run_execute(&pool, &sql_str, params).await }) {
        Ok(Ok(rows)) => LeanIOResult::ok(LeanOwned::from_u64(rows)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Begin a PostgreSQL transaction and return it as a Lean external object.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_begin(pool: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    let rt = match get_runtime() {
        Ok(rt) => rt,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    let result = block_on_sqlx(async move {
        let tx = pool
            .begin()
            .await
            .map_err(|e| format!("Failed to begin PostgreSQL transaction: {e}"))?;
        let (sender, rx) = tokio_mpsc::unbounded_channel();
        rt.spawn(tx_actor(tx, rx));
        Ok::<TxHandle, String>(TxHandle { sender })
    });

    match result {
        Ok(Ok(handle)) => LeanIOResult::ok(LeanOwned::from_external(tx_class(), handle)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL query inside a transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_query(
    tx: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params_json: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match parse_params(params_json.as_str()) {
        Ok(p) => p,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Query {
                sql: sql_str,
                params,
                reply: reply_tx,
            })
            .map_err(|_| "Transaction has already been closed".to_string())?;
        reply_rx
            .await
            .map_err(|_| "Transaction task terminated unexpectedly".to_string())?
    });

    match res {
        Ok(Ok(json)) => LeanIOResult::ok(LeanOwned::from_str(&json)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL statement inside a transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_execute(
    tx: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params_json: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match parse_params(params_json.as_str()) {
        Ok(p) => p,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Execute {
                sql: sql_str,
                params,
                reply: reply_tx,
            })
            .map_err(|_| "Transaction has already been closed".to_string())?;
        reply_rx
            .await
            .map_err(|_| "Transaction task terminated unexpectedly".to_string())?
    });

    match res {
        Ok(Ok(rows)) => LeanIOResult::ok(LeanOwned::from_u64(rows)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Commit a PostgreSQL transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_commit(tx: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Commit { reply: reply_tx })
            .map_err(|_| "Transaction has already been closed".to_string())?;
        reply_rx
            .await
            .map_err(|_| "Transaction task terminated unexpectedly".to_string())?
    });

    match res {
        Ok(Ok(())) => LeanIOResult::ok(unsafe { LeanOwned::from_raw(lean_box(0)) }),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Roll back a PostgreSQL transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_rollback(tx: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Rollback { reply: reply_tx })
            .map_err(|_| "Transaction has already been closed".to_string())?;
        reply_rx
            .await
            .map_err(|_| "Transaction task terminated unexpectedly".to_string())?
    });

    match res {
        Ok(Ok(())) => LeanIOResult::ok(unsafe { LeanOwned::from_raw(lean_box(0)) }),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

fn row_to_json(row: &PgRow) -> Result<Map<String, Value>, String> {
    let mut map = Map::with_capacity(row.len());

    for (idx, col) in row.columns().iter().enumerate() {
        let col_name = col.name();
        let raw = row
            .try_get_raw(idx)
            .map_err(|e| format!("Column '{col_name}' raw decode error: {e}"))?;

        let val = if raw.is_null() {
            Value::Null
        } else {
            let type_name = col.type_info().name();
            decode_column(row, idx, col_name, type_name)?
        };

        map.insert(col_name.to_owned(), val);
    }

    Ok(map)
}

fn decode_column(
    row: &PgRow,
    idx: usize,
    col_name: &str,
    type_name: &str,
) -> Result<Value, String> {
    let map_err =
        |e: sqlx::Error| format!("Failed to decode column '{col_name}' (type {type_name}): {e}");

    match type_name {
        "BOOL" => Ok(Value::Bool(row.try_get::<bool, _>(idx).map_err(map_err)?)),
        "INT2" => Ok(Value::from(row.try_get::<i16, _>(idx).map_err(map_err)?)),
        "INT4" => Ok(Value::from(row.try_get::<i32, _>(idx).map_err(map_err)?)),
        "INT8" => Ok(Value::from(row.try_get::<i64, _>(idx).map_err(map_err)?)),
        "FLOAT4" => {
            let v = row.try_get::<f32, _>(idx).map_err(map_err)?;
            serde_json::Number::from_f64(f64::from(v))
                .map(Value::Number)
                .ok_or_else(|| format!("Non-finite float4 value in column '{col_name}'"))
        }
        "FLOAT8" => {
            let v = row.try_get::<f64, _>(idx).map_err(map_err)?;
            serde_json::Number::from_f64(v)
                .map(Value::Number)
                .ok_or_else(|| format!("Non-finite float8 value in column '{col_name}'"))
        }
        "NUMERIC" => {
            let d = row
                .try_get::<sqlx::types::Decimal, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(d.to_string()))
        }
        "JSON" | "JSONB" => row.try_get::<Value, _>(idx).map_err(map_err),
        "TEXT" | "VARCHAR" | "BPCHAR" | "NAME" | "CHAR" | "CITEXT" | "UNKNOWN" => {
            Ok(Value::String(row.try_get::<String, _>(idx).map_err(map_err)?))
        }
        "UUID" => {
            let u = row.try_get::<sqlx::types::Uuid, _>(idx).map_err(map_err)?;
            Ok(Value::String(u.to_string()))
        }
        "TIMESTAMPTZ" => {
            let dt = row
                .try_get::<DateTime<Utc>, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(dt.to_rfc3339()))
        }
        "TIMESTAMP" => {
            let dt = row.try_get::<NaiveDateTime, _>(idx).map_err(map_err)?;
            Ok(Value::String(dt.to_string()))
        }
        "DATE" => {
            let d = row.try_get::<NaiveDate, _>(idx).map_err(map_err)?;
            Ok(Value::String(d.to_string()))
        }
        "TIME" => {
            let t = row.try_get::<NaiveTime, _>(idx).map_err(map_err)?;
            Ok(Value::String(t.to_string()))
        }
        "INTERVAL" => {
            let iv = row.try_get::<PgInterval, _>(idx).map_err(map_err)?;
            Ok(serde_json::json!({
                "months": iv.months,
                "days": iv.days,
                "microseconds": iv.microseconds,
            }))
        }
        "BYTEA" => {
            let bytes = row.try_get::<Vec<u8>, _>(idx).map_err(map_err)?;
            let mut hex = String::with_capacity(2 + bytes.len() * 2);
            hex.push_str("\\x");
            for b in bytes {
                let _ = write!(&mut hex, "{b:02x}");
            }
            Ok(Value::String(hex))
        }
        "TEXT[]" | "VARCHAR[]" => {
            let arr = row.try_get::<Vec<String>, _>(idx).map_err(map_err)?;
            Ok(Value::Array(arr.into_iter().map(Value::String).collect()))
        }
        "INT4[]" => {
            let arr = row.try_get::<Vec<i32>, _>(idx).map_err(map_err)?;
            Ok(Value::Array(arr.into_iter().map(Value::from).collect()))
        }
        "INT8[]" => {
            let arr = row.try_get::<Vec<i64>, _>(idx).map_err(map_err)?;
            Ok(Value::Array(arr.into_iter().map(Value::from).collect()))
        }
        "BOOL[]" => {
            let arr = row.try_get::<Vec<bool>, _>(idx).map_err(map_err)?;
            Ok(Value::Array(arr.into_iter().map(Value::Bool).collect()))
        }
        "UUID[]" => {
            let arr = row
                .try_get::<Vec<sqlx::types::Uuid>, _>(idx)
                .map_err(map_err)?;
            Ok(Value::Array(
                arr.into_iter()
                    .map(|u| Value::String(u.to_string()))
                    .collect(),
            ))
        }
        _ => match row.try_get::<String, _>(idx) {
            Ok(s) => Ok(Value::String(s)),
            Err(e) => Err(format!(
                "Unsupported PostgreSQL type '{type_name}' for column '{col_name}': {e}"
            )),
        },
    }
}
