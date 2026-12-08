use std::future::Future;
use std::str::FromStr;
use std::sync::{OnceLock, mpsc};
use std::time::Duration;

use lean_ffi::{LeanBorrowed, LeanExternalClass, LeanIOResult, LeanOwned, raw};
use serde_json::Value;
use sqlx::postgres::types::PgInterval;
use sqlx::postgres::{PgArguments, PgPoolOptions, PgRow, PgTypeInfo};
use sqlx::types::Json;
use sqlx::types::chrono::{DateTime, NaiveDate, NaiveDateTime, NaiveTime, Utc};
use sqlx::{
    Column, Encode, Executor, PgPool, Postgres, Row, Transaction, Type, TypeInfo, ValueRef,
};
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

enum RustSqlValue {
    Null,
    Bool(bool),
    Int16(i16),
    Int32(i32),
    Int64(i64),
    Float32(f32),
    Float64(f64),
    Text(String),
    Bytea(Vec<u8>),
    Uuid(String),
    Timestamptz(String),
    Timestamp(String),
    Date(String),
    Time(String),
    Decimal(String),
    Interval {
        microseconds: i64,
        months: i32,
        days: i32,
    },
    Json(String),
    Jsonb(String),
    Array {
        elem_type: String,
        items: Vec<RustSqlValue>,
    },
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

fn decode_value(item: LeanBorrowed<'_>) -> Result<RustSqlValue, String> {
    let tag = item.obj_tag();
    unsafe {
        match tag {
            0 => Ok(RustSqlValue::Null),
            1 => Ok(RustSqlValue::Bool(item.ctor_get_u8(0) != 0)),
            2 => Ok(RustSqlValue::Int16(item.ctor_get_u16(0) as i16)),
            3 => Ok(RustSqlValue::Int32(item.ctor_get_u32(0) as i32)),
            4 => Ok(RustSqlValue::Int64(item.ctor_get_u64(0) as i64)),
            5 => Ok(RustSqlValue::Float32(item.ctor_get_f32(0))),
            6 => Ok(RustSqlValue::Float64(item.ctor_get_f64(0))),
            7 => Ok(RustSqlValue::Text(item.ctor_get(0).as_str().to_owned())),
            8 => Ok(RustSqlValue::Bytea(item.ctor_get(0).as_byte_slice().to_vec())),
            9 => Ok(RustSqlValue::Uuid(item.ctor_get(0).as_str().to_owned())),
            10 => Ok(RustSqlValue::Timestamptz(item.ctor_get(0).as_str().to_owned())),
            11 => Ok(RustSqlValue::Timestamp(item.ctor_get(0).as_str().to_owned())),
            12 => Ok(RustSqlValue::Date(item.ctor_get(0).as_str().to_owned())),
            13 => Ok(RustSqlValue::Time(item.ctor_get(0).as_str().to_owned())),
            14 => Ok(RustSqlValue::Decimal(item.ctor_get(0).as_str().to_owned())),
            15 => Ok(RustSqlValue::Interval {
                microseconds: item.ctor_get_u64(0) as i64,
                months: item.ctor_get_u32(8) as i32,
                days: item.ctor_get_u32(12) as i32,
            }),
            16 => Ok(RustSqlValue::Json(item.ctor_get(0).as_str().to_owned())),
            17 => Ok(RustSqlValue::Jsonb(item.ctor_get(0).as_str().to_owned())),
            18 => {
                let elem_type = item.ctor_get(0).as_str().to_owned();
                let arr = item.ctor_get(1).as_array();
                let mut out = Vec::with_capacity(arr.len());
                for elem in arr.iter() {
                    out.push(decode_value(elem)?);
                }
                Ok(RustSqlValue::Array {
                    elem_type,
                    items: out,
                })
            }
            _ => Err(format!("Unknown FFISqlValue tag: {tag}")),
        }
    }
}

fn decode_params(params: LeanBorrowed<'_>) -> Result<Vec<RustSqlValue>, String> {
    let arr = params.as_array();
    let mut out = Vec::with_capacity(arr.len());
    for item in arr.iter() {
        out.push(decode_value(item)?);
    }
    Ok(out)
}

fn parse_naive_datetime(s: &str) -> Result<NaiveDateTime, String> {
    NaiveDateTime::parse_from_str(s, "%Y-%m-%dT%H:%M:%S%.f")
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%d %H:%M:%S%.f"))
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%dT%H:%M:%S"))
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%d %H:%M:%S"))
        .map_err(|e| format!("Invalid timestamp parameter '{s}': {e}"))
}

fn parse_naive_date(s: &str) -> Result<NaiveDate, String> {
    NaiveDate::parse_from_str(s, "%Y-%m-%d")
        .map_err(|e| format!("Invalid date parameter '{s}': {e}"))
}

fn parse_naive_time(s: &str) -> Result<NaiveTime, String> {
    NaiveTime::parse_from_str(s, "%H:%M:%S%.f")
        .or_else(|_| NaiveTime::parse_from_str(s, "%H:%M:%S"))
        .map_err(|e| format!("Invalid time parameter '{s}': {e}"))
}

fn bind_params<'q>(
    mut query: sqlx::query::Query<'q, Postgres, PgArguments>,
    params: Vec<RustSqlValue>,
) -> Result<sqlx::query::Query<'q, Postgres, PgArguments>, String> {
    for param in params {
        query = match param {
            RustSqlValue::Null => query.bind(UntypedNull),
            RustSqlValue::Bool(b) => query.bind(b),
            RustSqlValue::Int16(n) => query.bind(n),
            RustSqlValue::Int32(n) => query.bind(n),
            RustSqlValue::Int64(n) => query.bind(n),
            RustSqlValue::Float32(f) => query.bind(f),
            RustSqlValue::Float64(f) => query.bind(f),
            RustSqlValue::Text(s) => query.bind(s),
            RustSqlValue::Bytea(bs) => query.bind(bs),
            RustSqlValue::Uuid(s) => {
                let u = sqlx::types::Uuid::parse_str(&s)
                    .map_err(|e| format!("Invalid UUID parameter '{s}': {e}"))?;
                query.bind(u)
            }
            RustSqlValue::Timestamptz(s) => {
                let dt = DateTime::parse_from_rfc3339(&s)
                    .map_err(|e| format!("Invalid RFC3339 timestamptz parameter '{s}': {e}"))?
                    .with_timezone(&Utc);
                query.bind(dt)
            }
            RustSqlValue::Timestamp(s) => query.bind(parse_naive_datetime(&s)?),
            RustSqlValue::Date(s) => query.bind(parse_naive_date(&s)?),
            RustSqlValue::Time(s) => query.bind(parse_naive_time(&s)?),
            RustSqlValue::Decimal(s) => {
                let d = sqlx::types::Decimal::from_str(&s)
                    .map_err(|e| format!("Invalid decimal parameter '{s}': {e}"))?;
                query.bind(d)
            }
            RustSqlValue::Interval {
                microseconds,
                months,
                days,
            } => query.bind(PgInterval {
                months,
                days,
                microseconds,
            }),
            RustSqlValue::Json(s) | RustSqlValue::Jsonb(s) => {
                let v: Value = serde_json::from_str(&s)
                    .map_err(|e| format!("Invalid JSON parameter '{s}': {e}"))?;
                query.bind(Json(v))
            }
            RustSqlValue::Array { elem_type, items } => bind_array_param(query, &elem_type, items)?,
        };
    }
    Ok(query)
}

fn bind_array_param<'q>(
    query: sqlx::query::Query<'q, Postgres, PgArguments>,
    elem_type: &str,
    items: Vec<RustSqlValue>,
) -> Result<sqlx::query::Query<'q, Postgres, PgArguments>, String> {
    let Some(first) = items.iter().find(|v| !matches!(v, RustSqlValue::Null)) else {
        let len = items.len();
        return match elem_type {
            "" | "text" | "varchar" => Ok(query.bind(vec![None::<String>; len])),
            "boolean" | "bool" => Ok(query.bind(vec![None::<bool>; len])),
            "int2" => Ok(query.bind(vec![None::<i16>; len])),
            "int4" => Ok(query.bind(vec![None::<i32>; len])),
            "int8" => Ok(query.bind(vec![None::<i64>; len])),
            "float4" => Ok(query.bind(vec![None::<f32>; len])),
            "float8" => Ok(query.bind(vec![None::<f64>; len])),
            "bytea" => Ok(query.bind(vec![None::<Vec<u8>>; len])),
            "uuid" => Ok(query.bind(vec![None::<sqlx::types::Uuid>; len])),
            "timestamptz" => Ok(query.bind(vec![None::<DateTime<Utc>>; len])),
            "timestamp" => Ok(query.bind(vec![None::<NaiveDateTime>; len])),
            "date" => Ok(query.bind(vec![None::<NaiveDate>; len])),
            "time" => Ok(query.bind(vec![None::<NaiveTime>; len])),
            s if s == "decimal" || s == "numeric" || s.starts_with("numeric(") => {
                Ok(query.bind(vec![None::<sqlx::types::Decimal>; len]))
            }
            "interval" => Ok(query.bind(vec![None::<PgInterval>; len])),
            "json" | "jsonb" => Ok(query.bind(vec![None::<Json<Value>>; len])),
            other => Err(format!(
                "Unsupported empty/null SqlValue.array element type '{other}'"
            )),
        };
    };

    macro_rules! collect_array {
        ($pat:pat => $expr:expr, $expected:literal) => {{
            let mut out = Vec::with_capacity(items.len());
            for item in items {
                match item {
                    RustSqlValue::Null => out.push(None),
                    $pat => out.push(Some($expr)),
                    _ => return Err(format!("Mixed element types in SqlValue.array (expected {})", $expected)),
                }
            }
            Ok(query.bind(out))
        }};
    }

    match first {
        RustSqlValue::Null => unreachable!(),
        RustSqlValue::Bool(_) => collect_array!(RustSqlValue::Bool(v) => v, "bool"),
        RustSqlValue::Int16(_) => collect_array!(RustSqlValue::Int16(v) => v, "int16"),
        RustSqlValue::Int32(_) => collect_array!(RustSqlValue::Int32(v) => v, "int32"),
        RustSqlValue::Int64(_) => collect_array!(RustSqlValue::Int64(v) => v, "int64"),
        RustSqlValue::Float32(_) => collect_array!(RustSqlValue::Float32(v) => v, "float32"),
        RustSqlValue::Float64(_) => collect_array!(RustSqlValue::Float64(v) => v, "float64"),
        RustSqlValue::Text(_) => collect_array!(RustSqlValue::Text(v) => v, "text"),
        RustSqlValue::Bytea(_) => collect_array!(RustSqlValue::Bytea(v) => v, "bytea"),
        RustSqlValue::Uuid(_) => collect_array!(
            RustSqlValue::Uuid(s) => sqlx::types::Uuid::parse_str(&s)
                .map_err(|e| format!("Invalid UUID array element '{s}': {e}"))?,
            "uuid"
        ),
        RustSqlValue::Timestamptz(_) => collect_array!(
            RustSqlValue::Timestamptz(s) => DateTime::parse_from_rfc3339(&s)
                .map_err(|e| format!("Invalid RFC3339 timestamptz array element '{s}': {e}"))?
                .with_timezone(&Utc),
            "timestamptz"
        ),
        RustSqlValue::Timestamp(_) => collect_array!(
            RustSqlValue::Timestamp(s) => parse_naive_datetime(&s)?,
            "timestamp"
        ),
        RustSqlValue::Date(_) => collect_array!(
            RustSqlValue::Date(s) => parse_naive_date(&s)?,
            "date"
        ),
        RustSqlValue::Time(_) => collect_array!(
            RustSqlValue::Time(s) => parse_naive_time(&s)?,
            "time"
        ),
        RustSqlValue::Decimal(_) => collect_array!(
            RustSqlValue::Decimal(s) => sqlx::types::Decimal::from_str(&s)
                .map_err(|e| format!("Invalid decimal array element '{s}': {e}"))?,
            "decimal"
        ),
        RustSqlValue::Interval { .. } => collect_array!(
            RustSqlValue::Interval { microseconds, months, days } => PgInterval {
                months,
                days,
                microseconds,
            },
            "interval"
        ),
        RustSqlValue::Json(_) | RustSqlValue::Jsonb(_) => collect_array!(
            RustSqlValue::Json(s) | RustSqlValue::Jsonb(s) => {
                let v: Value = serde_json::from_str(&s)
                    .map_err(|e| format!("Invalid JSON array element '{s}': {e}"))?;
                Json(v)
            },
            "json/jsonb"
        ),
        RustSqlValue::Array { .. } => {
            Err("Nested SqlValue.array parameters are not supported".to_string())
        }
    }
}

fn format_sqlx_error(prefix: &str, err: sqlx::Error) -> String {
    match &err {
        sqlx::Error::Database(db_err) => {
            if let Some(code) = db_err.code() {
                format!("{prefix} [SQLSTATE {code}]: {db_err}")
            } else {
                format!("{prefix}: {db_err}")
            }
        }
        _ => format!("{prefix}: {err}"),
    }
}

async fn run_query<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<RustSqlValue>,
) -> Result<Vec<Vec<(String, RustSqlValue)>>, String>
where
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let rows = q
        .fetch_all(executor)
        .await
        .map_err(|e| format_sqlx_error("PostgreSQL query failed", e))?;

    let mut out = Vec::with_capacity(rows.len());
    for row in &rows {
        out.push(row_to_values(row)?);
    }
    Ok(out)
}

async fn run_execute<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<RustSqlValue>,
) -> Result<u64, String>
where
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let res = q
        .execute(executor)
        .await
        .map_err(|e| format_sqlx_error("PostgreSQL execute failed", e))?;
    Ok(res.rows_affected())
}

fn rust_value_to_lean(val: RustSqlValue) -> LeanOwned {
    match val {
        RustSqlValue::Null => LeanOwned::from_box(0),
        RustSqlValue::Bool(b) => LeanOwned::from_scalar_ctor(1, 1, |obj| unsafe {
            raw::lean_ffi_ctor_set_uint8(obj, 0, if b { 1 } else { 0 });
        }),
        RustSqlValue::Int16(n) => LeanOwned::from_scalar_ctor(2, 2, |obj| unsafe {
            raw::lean_ffi_ctor_set_uint16(obj, 0, n as u16);
        }),
        RustSqlValue::Int32(n) => LeanOwned::from_scalar_ctor(3, 4, |obj| unsafe {
            raw::lean_ffi_ctor_set_uint32(obj, 0, n as u32);
        }),
        RustSqlValue::Int64(n) => LeanOwned::from_scalar_ctor(4, 8, |obj| unsafe {
            raw::lean_ffi_ctor_set_uint64(obj, 0, n as u64);
        }),
        RustSqlValue::Float32(f) => LeanOwned::from_scalar_ctor(5, 4, |obj| unsafe {
            raw::lean_ffi_ctor_set_float32(obj, 0, f);
        }),
        RustSqlValue::Float64(f) => LeanOwned::from_scalar_ctor(6, 8, |obj| unsafe {
            raw::lean_ffi_ctor_set_float(obj, 0, f);
        }),
        RustSqlValue::Text(s) => LeanOwned::from_ctor(7, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Bytea(bs) => LeanOwned::from_ctor(8, vec![LeanOwned::from_bytes(&bs)]),
        RustSqlValue::Uuid(s) => LeanOwned::from_ctor(9, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Timestamptz(s) => LeanOwned::from_ctor(10, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Timestamp(s) => LeanOwned::from_ctor(11, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Date(s) => LeanOwned::from_ctor(12, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Time(s) => LeanOwned::from_ctor(13, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Decimal(s) => LeanOwned::from_ctor(14, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Interval {
            microseconds,
            months,
            days,
        } => LeanOwned::from_scalar_ctor(15, 16, |obj| unsafe {
            raw::lean_ffi_ctor_set_uint64(obj, 0, microseconds as u64);
            raw::lean_ffi_ctor_set_uint32(obj, 8, months as u32);
            raw::lean_ffi_ctor_set_uint32(obj, 12, days as u32);
        }),
        RustSqlValue::Json(s) => LeanOwned::from_ctor(16, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Jsonb(s) => LeanOwned::from_ctor(17, vec![LeanOwned::from_str(&s)]),
        RustSqlValue::Array { elem_type, items } => {
            let lean_items = items.into_iter().map(rust_value_to_lean).collect();
            LeanOwned::from_ctor(
                18,
                vec![LeanOwned::from_str(&elem_type), LeanOwned::from_array(lean_items)],
            )
        }
    }
}

fn rust_rows_to_lean(rows: Vec<Vec<(String, RustSqlValue)>>) -> LeanOwned {
    let lean_rows = rows
        .into_iter()
        .map(|cols| {
            let lean_cols = cols
                .into_iter()
                .map(|(name, val)| {
                    LeanOwned::from_ctor(
                        0,
                        vec![LeanOwned::from_str(&name), rust_value_to_lean(val)],
                    )
                })
                .collect();
            LeanOwned::from_array(lean_cols)
        })
        .collect();
    LeanOwned::from_array(lean_rows)
}

struct TxHandle {
    sender: tokio_mpsc::UnboundedSender<TxCommand>,
}

enum TxCommand {
    Query {
        sql: String,
        params: Vec<RustSqlValue>,
        reply: oneshot::Sender<Result<Vec<Vec<(String, RustSqlValue)>>, String>>,
    },
    Execute {
        sql: String,
        params: Vec<RustSqlValue>,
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
    connect_lazy: u8,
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
        if connect_lazy != 0 {
            opts.connect_lazy(&url)
                .map_err(|e| format!("Failed to configure PostgreSQL pool: {e}"))
        } else {
            opts.connect(&url)
                .await
                .map_err(|e| format!("Failed to connect to PostgreSQL: {e}"))
        }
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
        Ok(()) => LeanIOResult::ok(LeanOwned::from_box(0)),
        Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL query against a pool and return typed rows.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_query(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
        Ok(p) => p,
        Err(msg) => return LeanIOResult::error_string(&msg),
    };

    match block_on_sqlx(async move { run_query(&pool, &sql_str, params).await }) {
        Ok(Ok(rows)) => LeanIOResult::ok(rust_rows_to_lean(rows)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL statement against a pool and return affected row count.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_execute(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<PgPool>() }.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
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
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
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
        Ok(Ok(rows)) => LeanIOResult::ok(rust_rows_to_lean(rows)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized PostgreSQL statement inside a transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_tx_execute(
    tx: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let sender = unsafe { tx.external_data::<TxHandle>() }.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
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
        Ok(Ok(())) => LeanIOResult::ok(LeanOwned::from_box(0)),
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
        Ok(Ok(())) => LeanIOResult::ok(LeanOwned::from_box(0)),
        Ok(Err(msg)) | Err(msg) => LeanIOResult::error_string(&msg),
    }
}

fn row_to_values(row: &PgRow) -> Result<Vec<(String, RustSqlValue)>, String> {
    let mut cols = Vec::with_capacity(row.len());

    for (idx, col) in row.columns().iter().enumerate() {
        let col_name = col.name();
        let raw = row
            .try_get_raw(idx)
            .map_err(|e| format!("Column '{col_name}' raw decode error: {e}"))?;

        let val = if raw.is_null() {
            RustSqlValue::Null
        } else {
            let type_name = col.type_info().name();
            decode_column(row, idx, col_name, type_name)?
        };

        cols.push((col_name.to_owned(), val));
    }

    Ok(cols)
}

fn decode_column(
    row: &PgRow,
    idx: usize,
    col_name: &str,
    type_name: &str,
) -> Result<RustSqlValue, String> {
    let map_err =
        |e: sqlx::Error| format!("Failed to decode column '{col_name}' (type {type_name}): {e}");

    match type_name {
        "BOOL" => Ok(RustSqlValue::Bool(
            row.try_get::<bool, _>(idx).map_err(map_err)?,
        )),
        "INT2" => Ok(RustSqlValue::Int16(
            row.try_get::<i16, _>(idx).map_err(map_err)?,
        )),
        "INT4" => Ok(RustSqlValue::Int32(
            row.try_get::<i32, _>(idx).map_err(map_err)?,
        )),
        "INT8" => Ok(RustSqlValue::Int64(
            row.try_get::<i64, _>(idx).map_err(map_err)?,
        )),
        "FLOAT4" => Ok(RustSqlValue::Float32(
            row.try_get::<f32, _>(idx).map_err(map_err)?,
        )),
        "FLOAT8" => Ok(RustSqlValue::Float64(
            row.try_get::<f64, _>(idx).map_err(map_err)?,
        )),
        "NUMERIC" => {
            let d = row
                .try_get::<sqlx::types::Decimal, _>(idx)
                .map_err(map_err)?;
            Ok(RustSqlValue::Decimal(d.to_string()))
        }
        "JSON" => {
            let v = row.try_get::<Value, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Json(v.to_string()))
        }
        "JSONB" => {
            let v = row.try_get::<Value, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Jsonb(v.to_string()))
        }
        "TEXT" | "VARCHAR" | "BPCHAR" | "NAME" | "CHAR" | "CITEXT" | "UNKNOWN" => Ok(
            RustSqlValue::Text(row.try_get::<String, _>(idx).map_err(map_err)?),
        ),
        "UUID" => {
            let u = row.try_get::<sqlx::types::Uuid, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Uuid(u.to_string()))
        }
        "TIMESTAMPTZ" => {
            let dt = row.try_get::<DateTime<Utc>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Timestamptz(dt.to_rfc3339()))
        }
        "TIMESTAMP" => {
            let dt = row.try_get::<NaiveDateTime, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Timestamp(
                dt.format("%Y-%m-%dT%H:%M:%S%.9f").to_string(),
            ))
        }
        "DATE" => {
            let d = row.try_get::<NaiveDate, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Date(d.format("%Y-%m-%d").to_string()))
        }
        "TIME" => {
            let t = row.try_get::<NaiveTime, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Time(t.format("%H:%M:%S%.9f").to_string()))
        }
        "INTERVAL" => {
            let iv = row.try_get::<PgInterval, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Interval {
                microseconds: iv.microseconds,
                months: iv.months,
                days: iv.days,
            })
        }
        "BYTEA" => {
            let bytes = row.try_get::<Vec<u8>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Bytea(bytes))
        }
        "TEXT[]" | "VARCHAR[]" => {
            let arr = row.try_get::<Vec<String>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Array {
                elem_type: "text".to_string(),
                items: arr.into_iter().map(RustSqlValue::Text).collect(),
            })
        }
        "INT4[]" => {
            let arr = row.try_get::<Vec<i32>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Array {
                elem_type: "int4".to_string(),
                items: arr.into_iter().map(RustSqlValue::Int32).collect(),
            })
        }
        "INT8[]" => {
            let arr = row.try_get::<Vec<i64>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Array {
                elem_type: "int8".to_string(),
                items: arr.into_iter().map(RustSqlValue::Int64).collect(),
            })
        }
        "BOOL[]" => {
            let arr = row.try_get::<Vec<bool>, _>(idx).map_err(map_err)?;
            Ok(RustSqlValue::Array {
                elem_type: "boolean".to_string(),
                items: arr.into_iter().map(RustSqlValue::Bool).collect(),
            })
        }
        "UUID[]" => {
            let arr = row
                .try_get::<Vec<sqlx::types::Uuid>, _>(idx)
                .map_err(map_err)?;
            Ok(RustSqlValue::Array {
                elem_type: "uuid".to_string(),
                items: arr
                    .into_iter()
                    .map(|u| RustSqlValue::Uuid(u.to_string()))
                    .collect(),
            })
        }
        _ => match row.try_get::<String, _>(idx) {
            Ok(s) => Ok(RustSqlValue::Text(s)),
            Err(e) => Err(format!(
                "Unsupported PostgreSQL type '{type_name}' for column '{col_name}': {e}"
            )),
        },
    }
}
