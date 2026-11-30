use std::fmt::Write as _;
use std::future::Future;
use std::sync::{OnceLock, mpsc};

use lean_ffi::{
    LeanBorrowed, LeanIOResult, LeanOwned,
    raw::lean_box,
};
use serde_json::{Map, Value};
use sqlx::postgres::{PgPoolOptions, PgRow};
use sqlx::{Column, PgPool, Row, TypeInfo, ValueRef};

static RUNTIME: OnceLock<tokio::runtime::Runtime> = OnceLock::new();
static POOL: OnceLock<PgPool> = OnceLock::new();

fn block_on_sqlx<F, T>(fut: F) -> Result<T, String>
where
    F: Future<Output = T> + Send + 'static,
    T: Send + 'static,
{
    let rt = match RUNTIME.get() {
        Some(rt) => rt,
        None => {
            let built = tokio::runtime::Builder::new_multi_thread()
                .enable_all()
                .build()
                .map_err(|e| format!("Failed to build Tokio runtime: {e}"))?;
            let _ = RUNTIME.set(built);
            RUNTIME
                .get()
                .ok_or_else(|| "Failed to access initialized Tokio runtime".to_string())?
        }
    };

    let (tx, rx) = mpsc::sync_channel(1);
    rt.spawn(async move {
        let res = fut.await;
        let _ = tx.send(res);
    });

    rx.recv()
        .map_err(|e| format!("SQLx task failed to return a result: {e}"))
}

/// Initialize the internal PostgreSQL connection pool.
///
/// ```lean
/// @[extern "sqlx_pg_init"]
/// private opaque initRaw (databaseUrl : @& String) : IO Unit
/// ```
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_init(
    database_url: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    if POOL.get().is_some() {
        return LeanIOResult::error_string("SQLx pool is already initialized");
    }

    let url = database_url.as_str().to_owned();
    let connect_result = block_on_sqlx(async move {
        PgPoolOptions::new()
            .connect(&url)
            .await
            .map_err(|e| format!("Failed to connect to PostgreSQL: {e}"))
    });

    let pool = match connect_result {
        Ok(Ok(pool)) => pool,
        Ok(Err(msg)) | Err(msg) => return LeanIOResult::error_string(&msg),
    };

    if POOL.set(pool).is_err() {
        return LeanIOResult::error_string("SQLx pool is already initialized");
    }

    let unit = unsafe { LeanOwned::from_raw(lean_box(0)) };
    LeanIOResult::ok(unit)
}

/// Execute a parameterized PostgreSQL query and return the rows as a JSON array string.
///
/// ```lean
/// @[extern "sqlx_pg_query"]
/// private opaque queryRaw (sql : @& String) (params : @& Array String) : IO String
/// ```
#[unsafe(no_mangle)]
pub extern "C" fn sqlx_pg_query(
    sql: LeanBorrowed<'_>,
    params: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let Some(pool) = POOL.get().cloned() else {
        return LeanIOResult::error_string("SQLx pool is not initialized; call SQLx.init first");
    };

    let sql_str = sql.as_str().to_owned();
    let param_vec: Vec<String> = params
        .as_array()
        .iter()
        .map(|p| p.as_str().to_owned())
        .collect();

    let query_result = block_on_sqlx(async move {
        let mut q = sqlx::query(&sql_str);
        for p in &param_vec {
            q = q.bind(p);
        }
        let rows = q
            .fetch_all(&pool)
            .await
            .map_err(|e| format!("PostgreSQL query failed: {e}"))?;

        let mut json_rows = Vec::with_capacity(rows.len());
        for row in &rows {
            json_rows.push(Value::Object(row_to_json(row)?));
        }

        serde_json::to_string(&json_rows)
            .map_err(|e| format!("Failed to serialize query rows to JSON: {e}"))
    });

    match query_result {
        Ok(Ok(json)) => LeanIOResult::ok(LeanOwned::from_str(&json)),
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
    let map_err = |e: sqlx::Error| {
        format!("Failed to decode column '{col_name}' (type {type_name}): {e}")
    };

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
                .try_get::<sqlx::types::chrono::DateTime<sqlx::types::chrono::Utc>, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(dt.to_rfc3339()))
        }
        "TIMESTAMP" => {
            let dt = row
                .try_get::<sqlx::types::chrono::NaiveDateTime, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(dt.to_string()))
        }
        "DATE" => {
            let d = row
                .try_get::<sqlx::types::chrono::NaiveDate, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(d.to_string()))
        }
        "TIME" => {
            let t = row
                .try_get::<sqlx::types::chrono::NaiveTime, _>(idx)
                .map_err(map_err)?;
            Ok(Value::String(t.to_string()))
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
        _ => match row.try_get::<String, _>(idx) {
            Ok(s) => Ok(Value::String(s)),
            Err(e) => Err(format!(
                "Unsupported PostgreSQL type '{type_name}' for column '{col_name}': {e}"
            )),
        },
    }
}
