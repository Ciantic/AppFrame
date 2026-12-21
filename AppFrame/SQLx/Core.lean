module

public import AppFrame.Db
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.FFI.SQLx

namespace AppFrame.SQLx

open AppFrame.Sql
open AppFrame.Repository

private def ofFFI (e : AppFrame.FFI.SQLx.FFIDriverError) : DriverError :=
  let backend := Backend.mk e.backend
  let code? := if e.code.isEmpty then none else some e.code
  let kind := match e.category with
    | "uniqueViolation" => .uniqueViolation
    | "foreignKeyViolation" => .foreignKeyViolation
    | "notNullViolation" => .notNullViolation
    | "checkViolation" => .checkViolation
    | "busy" => .busy
    | "connection" => .connection
    | _ => .other code?
  { backend, kind, code := code?, detail := e.detail }

/-- Configuration options for opening a PostgreSQL or SQLite connection pool. -/
public structure PoolConfig where
  /-- Maximum pool connections (`none` uses 5 for PostgreSQL, 4 for SQLite files, 1 for SQLite `:memory:`). -/
  maxConnections : Option UInt32 := none
  minConnections : UInt32 := 0
  acquireTimeoutMs : UInt64 := 30000
  idleTimeoutMs : UInt64 := 600000
  /-- PostgreSQL only: defer initial connection until first query. -/
  connectLazy : Bool := true
  /-- SQLite only: busy timeout in milliseconds on each connection. -/
  busyTimeoutMs : UInt64 := 5000
  /-- SQLite only: create the database file if it does not already exist. -/
  createIfMissing : Bool := false
  /-- Clock source used to capture outer transaction timestamps (overridable in tests). -/
  clock : IO Std.Time.Timestamp := Std.Time.Timestamp.now
  /-- Optional UUIDv7 generator override used for SQLite `uuidV7` defaults (defaults to Rust `Uuid::now_v7`). -/
  uuidV7Gen : Option (IO String) := none

private partial def sqlValueToFfiValue (backend : Backend) : SqlValue → AppFrame.FFI.SQLx.FFISqlValue
  | .null => .null
  | .bool v => .bool v
  | .int16 v => .int16 v
  | .int32 v => .int32 v
  | .int64 v => .int64 v
  | .float32 v => .float32 v
  | .float64 v => .float64 v
  | .text v => .text v
  | .bytea v => .bytea v
  | .uuid v => .uuid v
  | .timestamptz v => .timestamptz v
  | .timestamp v => .timestamp v
  | .date v => .date v
  | .time v => .time v
  | .decimal v => .decimal v
  | .interval m d us => .interval us m d
  | .json v => .json v.compress
  | .jsonb v => .jsonb v.compress
  | .array vs elemType =>
    let elemName := match backend, elemType with
      | .postgres, some k => (AppFrame.Postgres.toPgTypeKind k).toSql
      | _, _ => ""
    .array elemName (vs.map (sqlValueToFfiValue backend))

private def encodeParams (backend : Backend) (params : Array SqlValue) :
    Array AppFrame.FFI.SQLx.FFISqlValue :=
  params.map (sqlValueToFfiValue backend)

private partial def ffiValueToSqlValue : AppFrame.FFI.SQLx.FFISqlValue → IO SqlValue
  | .null => pure .null
  | .bool v => pure (.bool v)
  | .int16 v => pure (.int16 v)
  | .int32 v => pure (.int32 v)
  | .int64 v => pure (.int64 v)
  | .float32 v => pure (.float32 v)
  | .float64 v => pure (.float64 v)
  | .text v => pure (.text v)
  | .bytea v => pure (.bytea v)
  | .uuid v => pure (.uuid v)
  | .timestamptz v => pure (.timestamptz v)
  | .timestamp v => pure (.timestamp v)
  | .date v => pure (.date v)
  | .time v => pure (.time v)
  | .decimal v => pure (.decimal v)
  | .interval us m d => pure (.interval m d us)
  | .json s =>
    match Lean.Json.parse s with
    | .ok j => pure (.json j)
    | .error err => throw <| IO.userError s!"Invalid JSON from database column: {err}"
  | .jsonb s =>
    match Lean.Json.parse s with
    | .ok j => pure (.jsonb j)
    | .error err => throw <| IO.userError s!"Invalid JSONB from database column: {err}"
  | .array _ vs => do
    let decoded ← vs.mapM ffiValueToSqlValue
    return .array decoded

private def decodeRawRows (rawRows : Array (Array (String × AppFrame.FFI.SQLx.FFISqlValue))) :
    IO (Array SqlRow) :=
  rawRows.mapM fun cols => do
    let decodedCols ← cols.mapM fun (name, val) => do
      let sqlVal ← ffiValueToSqlValue val
      return (name, sqlVal)
    return { columns := decodedCols }


private def session (backend : Backend) (handle : AppFrame.FFI.SQLx.Pool ⊕ AppFrame.FFI.SQLx.Tx) : Session where
  query sql params := do
    let binds := encodeParams backend params
    let res ← match handle with
      | .inl pool => AppFrame.FFI.SQLx.query pool sql binds
      | .inr tx => AppFrame.FFI.SQLx.txQuery tx sql binds
    match res with
    | .error e => return .error (ofFFI e)
    | .ok rows => return .ok (← decodeRawRows rows)
  execute sql params := do
    let binds := encodeParams backend params
    let res ← match handle with
      | .inl pool => AppFrame.FFI.SQLx.execute pool sql binds
      | .inr tx => AppFrame.FFI.SQLx.txExecute tx sql binds
    return res.mapError ofFFI

private def control (tx : AppFrame.FFI.SQLx.Tx) (sql : String) : IO (Except DriverError Unit) := do
  return ((← AppFrame.FFI.SQLx.txExecute tx sql #[]).mapError ofFFI).map (fun _ => ())

private def driver (pool : AppFrame.FFI.SQLx.Pool) (backend : Backend) (config : PoolConfig) : Driver where
  toSession := session backend (.inl pool)
  clock := config.clock
  uuidV7Gen := config.uuidV7Gen.getD AppFrame.FFI.SQLx.uuidV7
  beginTx := do
    let tx ← match ← AppFrame.FFI.SQLx.txBegin pool with
      | .ok tx => pure tx
      | .error err => return .error (ofFFI err)
    return .ok {
      toSession := session backend (.inr tx)
      commit := do return (← AppFrame.FFI.SQLx.txCommit tx).mapError ofFFI
      rollback := do return (← AppFrame.FFI.SQLx.txRollback tx).mapError ofFFI
      savepoint := fun name => control tx <|
        if backend == .postgres then Postgres.Transaction.savepointSql name
        else Sqlite.Transaction.savepointSql name
      release := fun name => control tx <|
        if backend == .postgres then Postgres.Transaction.releaseSavepointSql name
        else Sqlite.Transaction.releaseSavepointSql name
      rollbackTo := fun name => control tx <|
        if backend == .postgres then Postgres.Transaction.rollbackToSavepointSql name
        else Sqlite.Transaction.rollbackToSavepointSql name
    }

private def validateUrlScheme (target : Dialect) (url : String) : Except String Unit :=
  match target.backend with
  | .postgres =>
    if url.startsWith "postgres://" || url.startsWith "postgresql://" then .ok ()
    else .error s!"PostgreSQL target requires a 'postgres://' or 'postgresql://' URL (got '{url}')"
  | .sqlite =>
    if url.startsWith "sqlite:" || url == ":memory:" then .ok ()
    else .error s!"SQLite target requires a 'sqlite:' or ':memory:' URL (got '{url}')"
  | other => .error s!"Unsupported SQLx backend {other}"

/-- Open a database connection pool for `target`, run `f`, and close the pool even if `f` throws. -/
public def withPool (databaseUrl : String) (f : Db → IO α)
    (target : Dialect := .postgres) (config : PoolConfig := {}) : IO α := do
  if let .error msg := validateUrlScheme target databaseUrl then
    throw <| IO.userError msg
  let poolRes ← match target.backend with
    | .postgres =>
      let maxConn := config.maxConnections.getD 5
      AppFrame.FFI.SQLx.pgConnect databaseUrl maxConn config.minConnections
        config.acquireTimeoutMs config.idleTimeoutMs config.connectLazy
    | .sqlite =>
      let maxConn := config.maxConnections.getD 4
      AppFrame.FFI.SQLx.sqliteConnect databaseUrl maxConn config.minConnections
        config.acquireTimeoutMs config.idleTimeoutMs config.busyTimeoutMs config.createIfMissing
    | other => throw <| IO.userError s!"Unsupported SQLx backend {other}"
  let pool ← match poolRes with
    | .ok p => pure p
    | .error err => throw <| IO.userError (ofFFI err).toString
  try
    f (Db.ofDriver target (driver pool target.backend config))
  finally
    AppFrame.FFI.SQLx.poolClose pool

end AppFrame.SQLx
