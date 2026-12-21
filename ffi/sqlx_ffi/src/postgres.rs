use std::str::FromStr;
use std::time::Duration;

use serde_json::Value;
use sqlx::error::ErrorKind;
use sqlx::postgres::types::PgInterval;
use sqlx::postgres::{PgArguments, PgPoolOptions, PgRow, PgTypeInfo};
use sqlx::types::Json;
use sqlx::types::chrono::{DateTime, NaiveDate, NaiveDateTime, NaiveTime, Utc};
use sqlx::{
    Column, Encode, Executor, PgPool, Postgres, Row, Transaction, Type, TypeInfo, ValueRef,
};
use tokio::sync::mpsc as tokio_mpsc;

use crate::{DriverError, RustSqlValue, TxCommand};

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

pub(crate) fn classify_error(prefix: &str, err: sqlx::Error) -> DriverError {
    match &err {
        sqlx::Error::Database(db_err) => {
            let code = db_err.code().map(|c| c.into_owned()).unwrap_or_default();
            let category = match db_err.kind() {
                ErrorKind::UniqueViolation => "uniqueViolation",
                ErrorKind::ForeignKeyViolation => "foreignKeyViolation",
                ErrorKind::NotNullViolation => "notNullViolation",
                ErrorKind::CheckViolation => "checkViolation",
                _ => match code.as_str() {
                    "23505" => "uniqueViolation",
                    "23503" | "23001" => "foreignKeyViolation",
                    "23502" => "notNullViolation",
                    "23514" => "checkViolation",
                    "55P03" | "40P01" | "40001" => "busy",
                    _ => "other",
                },
            };
            DriverError::new("postgres", category, code, format!("{prefix}: {db_err}"))
        }
        sqlx::Error::PoolTimedOut => DriverError::new(
            "postgres",
            "busy",
            "",
            format!("{prefix}: pool acquire timed out: {err}"),
        ),
        sqlx::Error::Io(_) | sqlx::Error::PoolClosed | sqlx::Error::Protocol(_) => {
            DriverError::new("postgres", "connection", "", format!("{prefix}: {err}"))
        }
        _ => DriverError::new("postgres", "other", "", format!("{prefix}: {err}")),
    }
}

fn parse_naive_datetime(s: &str) -> Result<NaiveDateTime, DriverError> {
    NaiveDateTime::parse_from_str(s, "%Y-%m-%dT%H:%M:%S%.f")
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%d %H:%M:%S%.f"))
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%dT%H:%M:%S"))
        .or_else(|_| NaiveDateTime::parse_from_str(s, "%Y-%m-%d %H:%M:%S"))
        .map_err(|e| {
            DriverError::new(
                "postgres",
                "other",
                "",
                format!("Invalid timestamp parameter '{s}': {e}"),
            )
        })
}

fn parse_naive_date(s: &str) -> Result<NaiveDate, DriverError> {
    NaiveDate::parse_from_str(s, "%Y-%m-%d").map_err(|e| {
        DriverError::new(
            "postgres",
            "other",
            "",
            format!("Invalid date parameter '{s}': {e}"),
        )
    })
}

fn parse_naive_time(s: &str) -> Result<NaiveTime, DriverError> {
    NaiveTime::parse_from_str(s, "%H:%M:%S%.f")
        .or_else(|_| NaiveTime::parse_from_str(s, "%H:%M:%S"))
        .map_err(|e| {
            DriverError::new(
                "postgres",
                "other",
                "",
                format!("Invalid time parameter '{s}': {e}"),
            )
        })
}

fn bind_params<'q>(
    mut query: sqlx::query::Query<'q, Postgres, PgArguments>,
    params: Vec<RustSqlValue>,
) -> Result<sqlx::query::Query<'q, Postgres, PgArguments>, DriverError> {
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
                let u = sqlx::types::Uuid::parse_str(&s).map_err(|e| {
                    DriverError::new(
                        "postgres",
                        "other",
                        "",
                        format!("Invalid UUID parameter '{s}': {e}"),
                    )
                })?;
                query.bind(u)
            }
            RustSqlValue::Timestamptz(s) => {
                let dt = DateTime::parse_from_rfc3339(&s)
                    .map_err(|e| {
                        DriverError::new(
                            "postgres",
                            "other",
                            "",
                            format!("Invalid RFC3339 timestamptz parameter '{s}': {e}"),
                        )
                    })?
                    .with_timezone(&Utc);
                query.bind(dt)
            }
            RustSqlValue::Timestamp(s) => query.bind(parse_naive_datetime(&s)?),
            RustSqlValue::Date(s) => query.bind(parse_naive_date(&s)?),
            RustSqlValue::Time(s) => query.bind(parse_naive_time(&s)?),
            RustSqlValue::Decimal(s) => {
                let d = sqlx::types::Decimal::from_str(&s).map_err(|e| {
                    DriverError::new(
                        "postgres",
                        "other",
                        "",
                        format!("Invalid decimal parameter '{s}': {e}"),
                    )
                })?;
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
                let v: Value = serde_json::from_str(&s).map_err(|e| {
                    DriverError::new(
                        "postgres",
                        "other",
                        "",
                        format!("Invalid JSON parameter '{s}': {e}"),
                    )
                })?;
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
) -> Result<sqlx::query::Query<'q, Postgres, PgArguments>, DriverError> {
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
            other => Err(DriverError::new(
                "postgres",
                "other",
                "",
                format!("Unsupported empty/null SqlValue.array element type '{other}'"),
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
                    _ => {
                        return Err(DriverError::new(
                            "postgres",
                            "other",
                            "",
                            format!("Mixed element types in SqlValue.array (expected {})", $expected),
                        ))
                    }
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
            RustSqlValue::Uuid(s) => sqlx::types::Uuid::parse_str(&s).map_err(|e| {
                DriverError::new("postgres", "other", "", format!("Invalid UUID array element '{s}': {e}"))
            })?,
            "uuid"
        ),
        RustSqlValue::Timestamptz(_) => collect_array!(
            RustSqlValue::Timestamptz(s) => DateTime::parse_from_rfc3339(&s)
                .map_err(|e| DriverError::new("postgres", "other", "", format!("Invalid RFC3339 timestamptz array element '{s}': {e}")))?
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
            RustSqlValue::Decimal(s) => sqlx::types::Decimal::from_str(&s).map_err(|e| {
                DriverError::new("postgres", "other", "", format!("Invalid decimal array element '{s}': {e}"))
            })?,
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
                let v: Value = serde_json::from_str(&s).map_err(|e| {
                    DriverError::new("postgres", "other", "", format!("Invalid JSON array element '{s}': {e}"))
                })?;
                Json(v)
            },
            "json/jsonb"
        ),
        RustSqlValue::Array { .. } => Err(DriverError::new(
            "postgres",
            "other",
            "",
            "Nested SqlValue.array parameters are not supported".to_string(),
        )),
    }
}

pub(crate) async fn connect(
    url: String,
    max_connections: u32,
    min_connections: u32,
    acquire_timeout_ms: u64,
    idle_timeout_ms: u64,
    connect_lazy: bool,
) -> Result<PgPool, DriverError> {
    let mut opts = PgPoolOptions::new()
        .max_connections(max_connections.max(1))
        .min_connections(min_connections);
    if acquire_timeout_ms > 0 {
        opts = opts.acquire_timeout(Duration::from_millis(acquire_timeout_ms));
    }
    if idle_timeout_ms > 0 {
        opts = opts.idle_timeout(Some(Duration::from_millis(idle_timeout_ms)));
    }
    if connect_lazy {
        opts.connect_lazy(&url)
            .map_err(|e| classify_error("Failed to configure PostgreSQL pool", e))
    } else {
        let pool = opts
            .connect(&url)
            .await
            .map_err(|e| classify_error("Failed to connect to PostgreSQL", e))?;
        Ok(pool)
    }
}

pub(crate) async fn run_query<'e, E>(
    executor: E,
    sql: &str,
    params: Vec<RustSqlValue>,
) -> Result<Vec<Vec<(String, RustSqlValue)>>, DriverError>
where
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let rows = q
        .fetch_all(executor)
        .await
        .map_err(|e| classify_error("PostgreSQL query failed", e))?;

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
    E: Executor<'e, Database = Postgres>,
{
    let q = bind_params(sqlx::query(sql), params)?;
    let res = q
        .execute(executor)
        .await
        .map_err(|e| classify_error("PostgreSQL execute failed", e))?;
    Ok(res.rows_affected())
}

pub(crate) async fn tx_actor(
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
                    .map_err(|e| classify_error("PostgreSQL commit failed", e));
                let _ = reply.send(res);
                return;
            }
            TxCommand::Rollback { reply } => {
                let res = tx
                    .rollback()
                    .await
                    .map_err(|e| classify_error("PostgreSQL rollback failed", e));
                let _ = reply.send(res);
                return;
            }
        }
    }
}

fn row_to_values(row: &PgRow) -> Result<Vec<(String, RustSqlValue)>, DriverError> {
    let mut cols = Vec::with_capacity(row.len());

    for (idx, col) in row.columns().iter().enumerate() {
        let col_name = col.name();
        let raw = row.try_get_raw(idx).map_err(|e| {
            DriverError::new(
                "postgres",
                "other",
                "",
                format!("Column '{col_name}' raw decode error: {e}"),
            )
        })?;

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
) -> Result<RustSqlValue, DriverError> {
    let map_err = |e: sqlx::Error| {
        DriverError::new(
            "postgres",
            "other",
            "",
            format!("Failed to decode column '{col_name}' (type {type_name}): {e}"),
        )
    };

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
            Err(e) => Err(DriverError::new(
                "postgres",
                "other",
                "",
                format!("Unsupported PostgreSQL type '{type_name}' for column '{col_name}': {e}"),
            )),
        },
    }
}
