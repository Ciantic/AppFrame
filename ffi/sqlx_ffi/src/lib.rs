mod postgres;
mod sqlite;

use std::future::Future;
use std::sync::{OnceLock, mpsc};

use lean_ffi::{LeanBorrowed, LeanExternalClass, LeanIOResult, LeanOwned, raw};
use sqlx::{PgPool, SqlitePool};
use tokio::sync::{mpsc as tokio_mpsc, oneshot};
use uuid::Uuid;

static RUNTIME: OnceLock<tokio::runtime::Runtime> = OnceLock::new();
static POOL_CLASS: OnceLock<LeanExternalClass> = OnceLock::new();
static TX_CLASS: OnceLock<LeanExternalClass> = OnceLock::new();

#[derive(Clone)]
enum DbPool {
    Postgres(PgPool),
    Sqlite(SqlitePool),
}

fn pool_class() -> &'static LeanExternalClass {
    POOL_CLASS.get_or_init(LeanExternalClass::register::<DbPool>)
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

#[derive(Debug, Clone)]
pub(crate) struct DriverError {
    pub backend: &'static str,
    pub category: &'static str,
    pub code: String,
    pub detail: String,
}

impl DriverError {
    pub fn new(
        backend: &'static str,
        category: &'static str,
        code: impl Into<String>,
        detail: impl Into<String>,
    ) -> Self {
        Self {
            backend,
            category,
            code: code.into(),
            detail: detail.into(),
        }
    }

    fn to_lean(&self) -> LeanOwned {
        LeanOwned::from_ctor(
            0,
            vec![
                LeanOwned::from_str(self.backend),
                LeanOwned::from_str(self.category),
                LeanOwned::from_str(&self.code),
                LeanOwned::from_str(&self.detail),
            ],
        )
    }
}

fn except_ok(val: LeanOwned) -> LeanIOResult<LeanOwned> {
    // Lean `Except.ok` is tag 1
    LeanIOResult::ok(LeanOwned::from_ctor(1, vec![val]))
}

fn except_err(err: DriverError) -> LeanIOResult<LeanOwned> {
    // Lean `Except.error` is tag 0
    LeanIOResult::ok(LeanOwned::from_ctor(0, vec![err.to_lean()]))
}

pub(crate) enum RustSqlValue {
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
            8 => Ok(RustSqlValue::Bytea(
                item.ctor_get(0).as_byte_slice().to_vec(),
            )),
            9 => Ok(RustSqlValue::Uuid(item.ctor_get(0).as_str().to_owned())),
            10 => Ok(RustSqlValue::Timestamptz(
                item.ctor_get(0).as_str().to_owned(),
            )),
            11 => Ok(RustSqlValue::Timestamp(
                item.ctor_get(0).as_str().to_owned(),
            )),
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
                vec![
                    LeanOwned::from_str(&elem_type),
                    LeanOwned::from_array(lean_items),
                ],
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
    backend: &'static str,
    sender: tokio_mpsc::UnboundedSender<TxCommand>,
}

pub(crate) enum TxCommand {
    Query {
        sql: String,
        params: Vec<RustSqlValue>,
        reply: oneshot::Sender<Result<Vec<Vec<(String, RustSqlValue)>>, DriverError>>,
    },
    Execute {
        sql: String,
        params: Vec<RustSqlValue>,
        reply: oneshot::Sender<Result<u64, DriverError>>,
    },
    Commit {
        reply: oneshot::Sender<Result<(), DriverError>>,
    },
    Rollback {
        reply: oneshot::Sender<Result<(), DriverError>>,
    },
}

/// Generate a canonical lowercase UUIDv7 string using `uuid::Uuid::now_v7()`.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_uuid_v7() -> LeanIOResult<LeanOwned> {
    let s = Uuid::now_v7().to_string();
    LeanIOResult::ok(LeanOwned::from_str(&s))
}

/// Open a PostgreSQL connection pool.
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
    let result = block_on_sqlx(postgres::connect(
        url,
        max_connections,
        min_connections,
        acquire_timeout_ms,
        idle_timeout_ms,
        connect_lazy != 0,
    ));

    match result {
        Ok(Ok(pool)) => except_ok(LeanOwned::from_external(pool_class(), DbPool::Postgres(pool))),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new("postgres", "connection", "", msg)),
    }
}

/// Open a SQLite connection pool.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_sqlite_connect(
    database_url: LeanBorrowed<'_>,
    max_connections: u32,
    min_connections: u32,
    acquire_timeout_ms: u64,
    idle_timeout_ms: u64,
    busy_timeout_ms: u64,
    create_if_missing: u8,
) -> LeanIOResult<LeanOwned> {
    let url = database_url.as_str().to_owned();
    let result = block_on_sqlx(sqlite::connect(
        url,
        max_connections,
        min_connections,
        acquire_timeout_ms,
        idle_timeout_ms,
        busy_timeout_ms,
        create_if_missing != 0,
    ));

    match result {
        Ok(Ok(pool)) => except_ok(LeanOwned::from_external(pool_class(), DbPool::Sqlite(pool))),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new("sqlite", "connection", "", msg)),
    }
}

/// Close a connection pool (PostgreSQL or SQLite).
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pool_close(pool: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<DbPool>() }.clone();
    let res = block_on_sqlx(async move {
        match pool {
            DbPool::Postgres(p) => p.close().await,
            DbPool::Sqlite(p) => p.close().await,
        }
    });
    match res {
        Ok(()) => LeanIOResult::ok(LeanOwned::from_box(0)),
        Err(msg) => LeanIOResult::error_string(&msg),
    }
}

/// Execute a parameterized query against a pool and return typed rows or a structured `DriverError`.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_query(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<DbPool>() }.clone();
    let backend = match &pool {
        DbPool::Postgres(_) => "postgres",
        DbPool::Sqlite(_) => "sqlite",
    };
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
        Ok(p) => p,
        Err(msg) => return except_err(DriverError::new(backend, "other", "", msg)),
    };

    let res = block_on_sqlx(async move {
        match pool {
            DbPool::Postgres(p) => postgres::run_query(&p, &sql_str, params).await,
            DbPool::Sqlite(p) => sqlite::run_query(&p, &sql_str, params).await,
        }
    });

    match res {
        Ok(Ok(rows)) => except_ok(rust_rows_to_lean(rows)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Execute a parameterized statement against a pool and return affected rows or a structured `DriverError`.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_execute(
    pool: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<DbPool>() }.clone();
    let backend = match &pool {
        DbPool::Postgres(_) => "postgres",
        DbPool::Sqlite(_) => "sqlite",
    };
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
        Ok(p) => p,
        Err(msg) => return except_err(DriverError::new(backend, "other", "", msg)),
    };

    let res = block_on_sqlx(async move {
        match pool {
            DbPool::Postgres(p) => postgres::run_execute(&p, &sql_str, params).await,
            DbPool::Sqlite(p) => sqlite::run_execute(&p, &sql_str, params).await,
        }
    });

    match res {
        Ok(Ok(rows)) => except_ok(LeanOwned::from_u64(rows)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Begin a transaction (regular `BEGIN` on PostgreSQL; `BEGIN IMMEDIATE` on SQLite).
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_tx_begin(pool: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let pool = unsafe { pool.external_data::<DbPool>() }.clone();
    let backend = match &pool {
        DbPool::Postgres(_) => "postgres",
        DbPool::Sqlite(_) => "sqlite",
    };
    let rt = match get_runtime() {
        Ok(rt) => rt,
        Err(msg) => return except_err(DriverError::new(backend, "connection", "", msg)),
    };

    let res = block_on_sqlx(async move {
        match pool {
            DbPool::Postgres(p) => {
                let tx = p
                    .begin()
                    .await
                    .map_err(|e| postgres::classify_error("Failed to begin PostgreSQL transaction", e))?;
                let (sender, rx) = tokio_mpsc::unbounded_channel();
                rt.spawn(postgres::tx_actor(tx, rx));
                Ok(TxHandle {
                    backend: "postgres",
                    sender,
                })
            }
            DbPool::Sqlite(p) => {
                let tx = p
                    .begin_with("BEGIN IMMEDIATE")
                    .await
                    .map_err(|e| sqlite::classify_error("Failed to begin SQLite transaction", e))?;
                let (sender, rx) = tokio_mpsc::unbounded_channel();
                rt.spawn(sqlite::tx_actor(tx, rx));
                Ok(TxHandle {
                    backend: "sqlite",
                    sender,
                })
            }
        }
    });

    match res {
        Ok(Ok(handle)) => except_ok(LeanOwned::from_external(tx_class(), handle)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Execute a parameterized query inside an active transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_tx_query(
    tx: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let handle = unsafe { tx.external_data::<TxHandle>() };
    let backend = handle.backend;
    let sender = handle.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
        Ok(p) => p,
        Err(msg) => return except_err(DriverError::new(backend, "other", "", msg)),
    };

    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Query {
                sql: sql_str,
                params,
                reply: reply_tx,
            })
            .map_err(|_| {
                DriverError::new(backend, "connection", "", "Transaction has already been closed")
            })?;
        reply_rx.await.map_err(|_| {
            DriverError::new(
                backend,
                "connection",
                "",
                "Transaction task terminated unexpectedly",
            )
        })?
    });

    match res {
        Ok(Ok(rows)) => except_ok(rust_rows_to_lean(rows)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Execute a parameterized statement inside an active transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_tx_execute(
    tx: LeanBorrowed<'_>,
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let handle = unsafe { tx.external_data::<TxHandle>() };
    let backend = handle.backend;
    let sender = handle.sender.clone();
    let sql_str = sql.as_str().to_owned();
    let params = match decode_params(params) {
        Ok(p) => p,
        Err(msg) => return except_err(DriverError::new(backend, "other", "", msg)),
    };

    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Execute {
                sql: sql_str,
                params,
                reply: reply_tx,
            })
            .map_err(|_| {
                DriverError::new(backend, "connection", "", "Transaction has already been closed")
            })?;
        reply_rx.await.map_err(|_| {
            DriverError::new(
                backend,
                "connection",
                "",
                "Transaction task terminated unexpectedly",
            )
        })?
    });

    match res {
        Ok(Ok(rows)) => except_ok(LeanOwned::from_u64(rows)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Commit an active transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_tx_commit(tx: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let handle = unsafe { tx.external_data::<TxHandle>() };
    let backend = handle.backend;
    let sender = handle.sender.clone();
    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Commit { reply: reply_tx })
            .map_err(|_| {
                DriverError::new(backend, "connection", "", "Transaction has already been closed")
            })?;
        reply_rx.await.map_err(|_| {
            DriverError::new(
                backend,
                "connection",
                "",
                "Transaction task terminated unexpectedly",
            )
        })?
    });

    match res {
        Ok(Ok(())) => except_ok(LeanOwned::from_box(0)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}

/// Roll back an active transaction.
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_tx_rollback(tx: LeanBorrowed<'_>) -> LeanIOResult<LeanOwned> {
    let handle = unsafe { tx.external_data::<TxHandle>() };
    let backend = handle.backend;
    let sender = handle.sender.clone();
    let res = block_on_sqlx(async move {
        let (reply_tx, reply_rx) = oneshot::channel();
        sender
            .send(TxCommand::Rollback { reply: reply_tx })
            .map_err(|_| {
                DriverError::new(backend, "connection", "", "Transaction has already been closed")
            })?;
        reply_rx.await.map_err(|_| {
            DriverError::new(
                backend,
                "connection",
                "",
                "Transaction task terminated unexpectedly",
            )
        })?
    });

    match res {
        Ok(Ok(())) => except_ok(LeanOwned::from_box(0)),
        Ok(Err(err)) => except_err(err),
        Err(msg) => except_err(DriverError::new(backend, "connection", "", msg)),
    }
}
