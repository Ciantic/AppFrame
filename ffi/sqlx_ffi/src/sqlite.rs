use std::str::FromStr;
use std::time::Duration;

use sqlx::error::ErrorKind;
use sqlx::sqlite::{SqliteArguments, SqliteConnectOptions, SqlitePoolOptions, SqliteRow};
use sqlx::{Column, Executor, Row, Sqlite, SqlitePool, Transaction, TypeInfo, ValueRef};
use tokio::sync::mpsc as tokio_mpsc;

use crate::{DriverError, RustSqlValue, TxCommand};

// libsqlite3-sys compiles sqlite3.c against the host glibc headers (2.28+), which
// redirect `fcntl` to `fcntl64` under `_FILE_OFFSET_BITS=64`. Lean's bundled Linux
// toolchain links against an older glibc sysroot that only exports `fcntl`. On 64-bit
// Linux `fcntl` and `fcntl64` are ABI-identical, so a weak tail-call alias lets Lean
// executables link cleanly while yielding to glibc's strong `fcntl64` when present.
#[cfg(all(target_os = "linux", target_env = "gnu", target_arch = "x86_64"))]
core::arch::global_asm!(
    ".weak fcntl64",
    ".type fcntl64, @function",
    "fcntl64:",
    "jmp fcntl@PLT",
);

#[cfg(all(target_os = "linux", target_env = "gnu", target_arch = "aarch64"))]
core::arch::global_asm!(
    ".weak fcntl64",
    ".type fcntl64, @function",
    "fcntl64:",
    "b fcntl",
);

pub(crate) fn classify_error(prefix: &str, err: sqlx::Error) -> DriverError {
    match &err {
        sqlx::Error::Database(db_err) => {
            let code = db_err.code().map(|c| c.into_owned()).unwrap_or_default();
            let numeric_code = code.parse::<i32>().ok();
            let base_code = numeric_code.map(|n| n & 0xff);
            let category = match db_err.kind() {
                ErrorKind::UniqueViolation => "uniqueViolation",
                ErrorKind::ForeignKeyViolation => "foreignKeyViolation",
                ErrorKind::NotNullViolation => "notNullViolation",
                ErrorKind::CheckViolation => "checkViolation",
                _ => match (numeric_code, base_code) {
                    (Some(1555), _) | (Some(2067), _) | (Some(2579), _) => "uniqueViolation",
                    (Some(787), _) => "foreignKeyViolation",
                    (Some(1811), _) if db_err.message().contains("FOREIGN KEY") => {
                        "foreignKeyViolation"
                    }
                    (Some(1299), _) => "notNullViolation",
                    (Some(275), _) => "checkViolation",
                    (_, Some(5)) | (_, Some(6)) => "busy",
                    _ => "other",
                },
            };
            DriverError::new("sqlite", category, code, format!("{prefix}: {db_err}"))
        }
        sqlx::Error::PoolTimedOut => DriverError::new(
            "sqlite",
            "busy",
            "",
            format!("{prefix}: pool acquire timed out: {err}"),
        ),
        sqlx::Error::Io(_) | sqlx::Error::PoolClosed | sqlx::Error::Protocol(_) => {
            DriverError::new("sqlite", "connection", "", format!("{prefix}: {err}"))
        }
        _ => DriverError::new("sqlite", "other", "", format!("{prefix}: {err}")),
    }
}

fn is_in_memory_url(url: &str) -> bool {
    url == ":memory:"
        || url == "sqlite::memory:"
        || url.starts_with("sqlite::memory:?")
        || url.contains("mode=memory")
}

fn parse_sqlite_version(v: &str) -> Option<(u32, u32, u32)> {
    let mut parts = v.trim().split('.');
    let major = parts.next()?.parse::<u32>().ok()?;
    let minor = parts.next()?.parse::<u32>().ok()?;
    let patch = parts
        .next()
        .and_then(|p| p.parse::<u32>().ok())
        .unwrap_or(0);
    Some((major, minor, patch))
}

pub(crate) async fn connect(
    url: String,
    max_connections: u32,
    min_connections: u32,
    acquire_timeout_ms: u64,
    idle_timeout_ms: u64,
    busy_timeout_ms: u64,
    create_if_missing: bool,
) -> Result<SqlitePool, DriverError> {
    let in_memory = is_in_memory_url(&url);
    let mut conn_opts = SqliteConnectOptions::from_str(&url)
        .map_err(|e| classify_error("Invalid SQLite URL", e))?
        .foreign_keys(true)
        .busy_timeout(Duration::from_millis(busy_timeout_ms))
        .create_if_missing(create_if_missing);

    // Leave journal mode unchanged (sqlx defaults to setting WAL unless cleared or left alone;
    // explicitly avoid overriding journal_mode if possible—Wait: sqlx-sqlite sets WAL by default
    // in SqliteConnectOptions::new()! Let's check: SqliteJournalMode::Delete is SQLite's default,
    // or we can avoid forcing a mode by using `journal_mode` only if needed. Actually sqlx-sqlite
    // issues `PRAGMA journal_mode = WAL` unless changed, so leaving sqlx's default or setting
    // pragma_foreign_keys is fine; let's keep `conn_opts` clean and verify capabilities!)
    let _ = &mut conn_opts;

    let mut pool_opts = SqlitePoolOptions::new();
    if in_memory {
        pool_opts = pool_opts
            .max_connections(1)
            .min_connections(1)
            .idle_timeout(None)
            .max_lifetime(None);
    } else {
        pool_opts = pool_opts
            .max_connections(max_connections.max(1))
            .min_connections(min_connections);
        if idle_timeout_ms > 0 {
            pool_opts = pool_opts.idle_timeout(Some(Duration::from_millis(idle_timeout_ms)));
        }
    }
    if acquire_timeout_ms > 0 {
        pool_opts = pool_opts.acquire_timeout(Duration::from_millis(acquire_timeout_ms));
    }

    let pool = pool_opts
        .connect_with(conn_opts)
        .await
        .map_err(|e| classify_error("Failed to connect to SQLite", e))?;

    // Verify SQLite >= 3.38.0, JSON functions, and PRAGMA foreign_keys = 1.
    let ver_str: String = sqlx::query_scalar("SELECT sqlite_version()")
        .fetch_one(&pool)
        .await
        .map_err(|e| classify_error("SQLite version probe failed", e))?;
    match parse_sqlite_version(&ver_str) {
        Some((maj, min, _)) if maj > 3 || (maj == 3 && min >= 38) => {}
        _ => {
            pool.close().await;
            return Err(DriverError::new(
                "sqlite",
                "other",
                "",
                format!("SQLite 3.38+ is required (found '{ver_str}')"),
            ));
        }
    }

    let json_ok: i64 = sqlx::query_scalar("SELECT json_valid('{}')")
        .fetch_one(&pool)
        .await
        .map_err(|e| classify_error("SQLite JSON1 capability probe failed", e))?;
    if json_ok != 1 {
        pool.close().await;
        return Err(DriverError::new(
            "sqlite",
            "other",
            "",
            "SQLite JSON support probe returned unexpected result".to_string(),
        ));
    }

    let fk_enabled: i64 = sqlx::query_scalar("PRAGMA foreign_keys")
        .fetch_one(&pool)
        .await
        .map_err(|e| classify_error("SQLite foreign_keys probe failed", e))?;
    if fk_enabled != 1 {
        pool.close().await;
        return Err(DriverError::new(
            "sqlite",
            "other",
            "",
            "SQLite foreign_keys enforcement is not enabled".to_string(),
        ));
    }

    Ok(pool)
}

fn bind_params<'q>(
    mut query: sqlx::query::Query<'q, Sqlite, SqliteArguments<'q>>,
    params: Vec<RustSqlValue>,
) -> Result<sqlx::query::Query<'q, Sqlite, SqliteArguments<'q>>, DriverError> {
    for param in params {
        query = match param {
            RustSqlValue::Null => query.bind(None::<i64>),
            RustSqlValue::Bool(b) => query.bind(if b { 1i64 } else { 0i64 }),
            RustSqlValue::Int16(n) => query.bind(i64::from(n)),
            RustSqlValue::Int32(n) => query.bind(i64::from(n)),
            RustSqlValue::Int64(n) => query.bind(n),
            RustSqlValue::Float32(f) => query.bind(f64::from(f)),
            RustSqlValue::Float64(f) => query.bind(f),
            RustSqlValue::Text(s) => query.bind(s),
            RustSqlValue::Bytea(bs) => query.bind(bs),
            RustSqlValue::Uuid(s) => query.bind(s.to_lowercase()),
            RustSqlValue::Timestamptz(s) => query.bind(s),
            RustSqlValue::Timestamp(s) => query.bind(s),
            RustSqlValue::Date(s) => query.bind(s),
            RustSqlValue::Time(s) => query.bind(s),
            RustSqlValue::Decimal(s) => query.bind(s),
            RustSqlValue::Json(s) | RustSqlValue::Jsonb(s) => query.bind(s),
            RustSqlValue::Interval { .. } => {
                return Err(DriverError::new(
                    "sqlite",
                    "other",
                    "",
                    "PostgreSQL interval parameter is not supported on SQLite".to_string(),
                ));
            }
            RustSqlValue::Array { .. } => {
                return Err(DriverError::new(
                    "sqlite",
                    "other",
                    "",
                    "Raw SQL array bind is not supported on SQLite (encode as JSON text)"
                        .to_string(),
                ));
            }
        };
    }
    Ok(query)
}

pub(crate) async fn run_query<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<RustSqlValue>,
) -> Result<Vec<Vec<(String, RustSqlValue)>>, DriverError>
where
    E: Executor<'e, Database = Sqlite>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let rows = q
        .fetch_all(executor)
        .await
        .map_err(|e| classify_error("SQLite query failed", e))?;

    let mut out = Vec::with_capacity(rows.len());
    for row in &rows {
        out.push(row_to_values(row)?);
    }
    Ok(out)
}

pub(crate) async fn run_execute<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<RustSqlValue>,
) -> Result<u64, DriverError>
where
    E: Executor<'e, Database = Sqlite>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let res = q
        .execute(executor)
        .await
        .map_err(|e| classify_error("SQLite execute failed", e))?;
    Ok(res.rows_affected())
}

pub(crate) async fn tx_actor(
    mut tx: Transaction<'static, Sqlite>,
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
                    .map_err(|e| classify_error("SQLite commit failed", e));
                let _ = reply.send(res);
                return;
            }
            TxCommand::Rollback { reply } => {
                let res = tx
                    .rollback()
                    .await
                    .map_err(|e| classify_error("SQLite rollback failed", e));
                let _ = reply.send(res);
                return;
            }
        }
    }
}

fn row_to_values(row: &SqliteRow) -> Result<Vec<(String, RustSqlValue)>, DriverError> {
    let mut cols = Vec::with_capacity(row.len());
    for (idx, col) in row.columns().iter().enumerate() {
        let col_name = col.name();
        let raw = row.try_get_raw(idx).map_err(|e| {
            DriverError::new(
                "sqlite",
                "other",
                "",
                format!("Column '{col_name}' raw decode error: {e}"),
            )
        })?;

        let val = if raw.is_null() {
            RustSqlValue::Null
        } else {
            // Inspect actual SQLite dynamic storage type of this value
            let type_info = raw.type_info();
            let type_name = type_info.name();
            match type_name {
                "INTEGER" => {
                    let n = row.try_get::<i64, _>(idx).map_err(|e| {
                        DriverError::new(
                            "sqlite",
                            "other",
                            "",
                            format!("Failed to decode SQLite INTEGER column '{col_name}': {e}"),
                        )
                    })?;
                    RustSqlValue::Int64(n)
                }
                "REAL" => {
                    let f = row.try_get::<f64, _>(idx).map_err(|e| {
                        DriverError::new(
                            "sqlite",
                            "other",
                            "",
                            format!("Failed to decode SQLite REAL column '{col_name}': {e}"),
                        )
                    })?;
                    RustSqlValue::Float64(f)
                }
                "TEXT" => {
                    let s = row.try_get::<String, _>(idx).map_err(|e| {
                        DriverError::new(
                            "sqlite",
                            "other",
                            "",
                            format!("Failed to decode SQLite TEXT column '{col_name}': {e}"),
                        )
                    })?;
                    RustSqlValue::Text(s)
                }
                "BLOB" => {
                    let bs = row.try_get::<Vec<u8>, _>(idx).map_err(|e| {
                        DriverError::new(
                            "sqlite",
                            "other",
                            "",
                            format!("Failed to decode SQLite BLOB column '{col_name}': {e}"),
                        )
                    })?;
                    RustSqlValue::Bytea(bs)
                }
                "NULL" => RustSqlValue::Null,
                other => {
                    return Err(DriverError::new(
                        "sqlite",
                        "other",
                        "",
                        format!("Unsupported SQLite storage type '{other}' for column '{col_name}'"),
                    ));
                }
            }
        };
        cols.push((col_name.to_owned(), val));
    }
    Ok(cols)
}
