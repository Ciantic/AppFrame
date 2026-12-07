module

public import AppFrame.Postgres
import AppFrame.FFI.SQLx

namespace AppFrame.SQLx

/-- Opaque handle to a PostgreSQL connection pool managed by `sqlx`. -/
public def Pool : Type := AppFrame.FFI.SQLx.Pool

public instance : Nonempty Pool := inferInstanceAs (Nonempty AppFrame.FFI.SQLx.Pool)

private abbrev Tx := AppFrame.FFI.SQLx.Tx

/-- Configuration options for opening a PostgreSQL connection pool. -/
public structure PoolConfig where
  maxConnections : UInt32 := 5
  minConnections : UInt32 := 0
  acquireTimeoutMs : UInt64 := 30000
  idleTimeoutMs : UInt64 := 600000
  deriving Repr, BEq

private partial def sqlValueToFfiValue : AppFrame.Postgres.SqlValue → AppFrame.FFI.SQLx.FFISqlValue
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
    .array (elemType.map AppFrame.Postgres.PgTypeKind.toSql |>.getD "") (vs.map sqlValueToFfiValue)

private def encodeParams (params : Array AppFrame.Postgres.SqlValue) : Array AppFrame.FFI.SQLx.FFISqlValue :=
  params.map sqlValueToFfiValue

private partial def ffiValueToSqlValue : AppFrame.FFI.SQLx.FFISqlValue → IO AppFrame.Postgres.SqlValue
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
    | .error err => throw <| IO.userError s!"Invalid JSON from PostgreSQL column: {err}"
  | .jsonb s =>
    match Lean.Json.parse s with
    | .ok j => pure (.jsonb j)
    | .error err => throw <| IO.userError s!"Invalid JSONB from PostgreSQL column: {err}"
  | .array _ vs => do
    let decoded ← vs.mapM ffiValueToSqlValue
    return .array decoded

private def decodeRows (rawRows : Array (Array (String × AppFrame.FFI.SQLx.FFISqlValue))) : IO (Array AppFrame.Postgres.SqlRow) :=
  rawRows.mapM fun cols => do
    let decodedCols ← cols.mapM fun (name, val) => do
      let sqlVal ← ffiValueToSqlValue val
      return (name, sqlVal)
    return { columns := decodedCols }

/-- Open a PostgreSQL connection pool. -/
public def connect (databaseUrl : String) (config : PoolConfig := {}) : IO Pool :=
  AppFrame.FFI.SQLx.connect databaseUrl config.maxConnections config.minConnections config.acquireTimeoutMs config.idleTimeoutMs

/-- Close a PostgreSQL connection pool. -/
public def Pool.close (pool : Pool) : IO Unit :=
  AppFrame.FFI.SQLx.poolClose pool

/-- Open a pool, run `f`, and close the pool even if `f` throws. -/
public def withPool (databaseUrl : String) (f : Pool → IO α) (config : PoolConfig := {}) : IO α := do
  let pool ← connect databaseUrl config
  try
    f pool
  finally
    pool.close

/-- Execute a parameterized PostgreSQL query and return typed `SqlRow`s. -/
public def Pool.query (pool : Pool) (sql : String)
    (params : Array AppFrame.Postgres.SqlValue := #[]) : IO (Array AppFrame.Postgres.SqlRow) := do
  let raw ← AppFrame.FFI.SQLx.query pool sql (encodeParams params)
  decodeRows raw

/-- Execute a parameterized PostgreSQL statement and return the number of affected rows. -/
public def Pool.execute (pool : Pool) (sql : String)
    (params : Array AppFrame.Postgres.SqlValue := #[]) : IO UInt64 :=
  AppFrame.FFI.SQLx.execute pool sql (encodeParams params)

private inductive TxNestableInner where
  | pool (pool : Pool)
  | tx (tx : Tx) (depth : Nat)

/-- Opaque nestable transaction handle supporting lazy transactions and savepoints without exposing `commit`/`rollback`. -/
public structure TxNestable where
  private inner : TxNestableInner

/-- Wrap a `Pool` as a lazy `TxNestable` that runs queries on the pool until `withTx` is called. -/
public def TxNestable.fromPool (pool : Pool) : TxNestable :=
  { inner := .pool pool }

/-- Execute a parameterized PostgreSQL query and return typed `SqlRow`s. -/
public def TxNestable.query (self : TxNestable) (sql : String)
    (params : Array AppFrame.Postgres.SqlValue := #[]) : IO (Array AppFrame.Postgres.SqlRow) := do
  match self.inner with
  | .pool p => p.query sql params
  | .tx t _ =>
    let raw ← AppFrame.FFI.SQLx.txQuery t sql (encodeParams params)
    decodeRows raw

/-- Execute a parameterized PostgreSQL statement and return affected rows. -/
public def TxNestable.execute (self : TxNestable) (sql : String)
    (params : Array AppFrame.Postgres.SqlValue := #[]) : IO UInt64 :=
  match self.inner with
  | .pool p => p.execute sql params
  | .tx t _ => AppFrame.FFI.SQLx.txExecute t sql (encodeParams params)

/-- Run `f` inside a PostgreSQL transaction, committing if `f` returns `(true, res)` or rolling back if `(false, res)` or on error. -/
public def Pool.withTxIf (pool : Pool) (f : TxNestable → IO (Bool × α)) : IO α := do
  let tx ← AppFrame.FFI.SQLx.txBegin pool
  try
    let (shouldCommit, res) ← f { inner := .tx tx 0 }
    if shouldCommit then
      AppFrame.FFI.SQLx.txCommit tx
    else
      AppFrame.FFI.SQLx.txRollback tx
    return res
  catch e =>
    try AppFrame.FFI.SQLx.txRollback tx catch _ => pure ()
    throw e

/-- Run `f` inside a PostgreSQL transaction, committing on success or rolling back on error. -/
public def Pool.withTx (pool : Pool) (f : TxNestable → IO α) : IO α :=
  pool.withTxIf fun tx => do
    let res ← f tx
    return (true, res)

private def Tx.exec (tx : Tx) (sql : String) : IO Unit :=
  discard <| AppFrame.FFI.SQLx.txExecute tx sql #[]

/-- Run `f` inside a transaction (if backed by a pool) or a nested PostgreSQL `SAVEPOINT` (if already in a transaction),
committing/releasing if `f` returns `(true, res)` or rolling back if `(false, res)` or on error. -/
public def TxNestable.withTxIf (self : TxNestable) (f : TxNestable → IO (Bool × α)) : IO α := do
  match self.inner with
  | .pool p => p.withTxIf f
  | .tx t depth =>
    let nextDepth := depth + 1
    let sp := s!"sp_{nextDepth}"
    t.exec s!"SAVEPOINT {sp}"
    try
      let (shouldCommit, res) ← f { inner := .tx t nextDepth }
      if shouldCommit then
        t.exec s!"RELEASE SAVEPOINT {sp}"
      else
        t.exec s!"ROLLBACK TO SAVEPOINT {sp}"
        t.exec s!"RELEASE SAVEPOINT {sp}"
      return res
    catch e =>
      try
        t.exec s!"ROLLBACK TO SAVEPOINT {sp}"
        t.exec s!"RELEASE SAVEPOINT {sp}"
      catch _ => pure ()
      throw e

/-- Run `f` inside a transaction (if backed by a pool) or a nested PostgreSQL `SAVEPOINT` (if already in a transaction). -/
public def TxNestable.withTx (self : TxNestable) (f : TxNestable → IO α) : IO α :=
  self.withTxIf fun tx => do
    let res ← f tx
    return (true, res)

/-- Classification of common PostgreSQL `SQLSTATE` error codes. -/
public inductive SqlErrorKind where
  | uniqueViolation
  | foreignKeyViolation
  | notNullViolation
  | checkViolation
  | other (code : Option String)
  deriving Repr, BEq, DecidableEq

/-- Extract the 5-character PostgreSQL `SQLSTATE` code from a `sqlx_ffi` error message
formatted with `[SQLSTATE XXXXX]`. -/
public def extractSqlState? (errMsg : String) : Option String :=
  match errMsg.splitOn "[SQLSTATE " with
  | _ :: rest :: _ =>
    match rest.splitOn "]" with
    | code :: _ => if code.isEmpty then none else some code
    | [] => none
  | _ => none

/-- Classify a `sqlx_ffi` error message into a `SqlErrorKind` based on its `SQLSTATE`. -/
public def classifySqlError (errMsg : String) : SqlErrorKind :=
  match extractSqlState? errMsg with
  | some "23505" => .uniqueViolation
  | some "23503" => .foreignKeyViolation
  | some "23502" => .notNullViolation
  | some "23514" => .checkViolation
  | other => .other other

end AppFrame.SQLx
