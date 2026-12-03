module

public import AppFrame.Postgres

namespace AppFrame.Runner.SQLx

private opaque PoolPointed : NonemptyType
/-- Opaque handle to a PostgreSQL connection pool managed by `sqlx`. -/
public def Pool : Type := PoolPointed.type
public instance : Nonempty Pool := PoolPointed.property

private opaque TxPointed : NonemptyType
private def Tx : Type := TxPointed.type
private instance : Nonempty Tx := TxPointed.property

/-- Configuration options for opening a PostgreSQL connection pool. -/
public structure PoolConfig where
  maxConnections : UInt32 := 5
  minConnections : UInt32 := 0
  acquireTimeoutMs : UInt64 := 30000
  idleTimeoutMs : UInt64 := 600000
  deriving Repr, BEq

/-- FFI transport representation of `SqlParam` (JSON/JSONB carried as compressed JSON string). -/
private inductive FfiParam where
  | null
  | bool (v : Bool)
  | int16 (v : Int16)
  | int32 (v : Int32)
  | int64 (v : Int64)
  | float32 (v : Float32)
  | float64 (v : Float)
  | text (v : String)
  | bytea (v : ByteArray)
  | uuid (v : String)
  | timestamptz (v : String)
  | timestamp (v : String)
  | date (v : String)
  | time (v : String)
  | decimal (v : String)
  | json (v : String)
  | jsonb (v : String)

/-- FFI transport representation of `SqlValue` (JSON/JSONB carried as serialized JSON string). -/
private inductive FfiValue where
  | null
  | bool (v : Bool)
  | int16 (v : Int16)
  | int32 (v : Int32)
  | int64 (v : Int64)
  | float32 (v : Float32)
  | float64 (v : Float)
  | text (v : String)
  | bytea (v : ByteArray)
  | uuid (v : String)
  | timestamptz (v : String)
  | timestamp (v : String)
  | date (v : String)
  | time (v : String)
  | decimal (v : String)
  | interval (microseconds : Int64) (months : Int32) (days : Int32)
  | json (v : String)
  | jsonb (v : String)
  | array (v : Array FfiValue)

private def toFfiParam : AppFrame.Postgres.SqlParam → FfiParam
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
  | .json v => .json v.compress
  | .jsonb v => .jsonb v.compress

private def encodeParams (params : Array AppFrame.Postgres.SqlParam) : Array FfiParam :=
  params.map toFfiParam

private partial def ffiValueToSqlValue : FfiValue → IO AppFrame.Postgres.SqlValue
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
  | .array vs => do
    let decoded ← vs.mapM ffiValueToSqlValue
    return .array decoded

private def decodeRows (rawRows : Array (Array (String × FfiValue))) : IO (Array AppFrame.Postgres.SqlRow) :=
  rawRows.mapM fun cols => do
    let decodedCols ← cols.mapM fun (name, val) => do
      let sqlVal ← ffiValueToSqlValue val
      return (name, sqlVal)
    return { columns := decodedCols }

@[extern "sqlx_pg_connect"]
private opaque connectRaw
  (databaseUrl : @& String)
  (maxConnections : UInt32)
  (minConnections : UInt32)
  (acquireTimeoutMs : UInt64)
  (idleTimeoutMs : UInt64) : IO Pool

@[extern "sqlx_pg_pool_close"]
private opaque poolCloseRaw (pool : @& Pool) : IO Unit

@[extern "sqlx_pg_query"]
private opaque queryRaw (pool : @& Pool) (sql : @& String) (params : @& Array FfiParam) :
  IO (Array (Array (String × FfiValue)))

@[extern "sqlx_pg_execute"]
private opaque executeRaw (pool : @& Pool) (sql : @& String) (params : @& Array FfiParam) : IO UInt64

@[extern "sqlx_pg_tx_begin"]
private opaque txBeginRaw (pool : @& Pool) : IO Tx

@[extern "sqlx_pg_tx_query"]
private opaque txQueryRaw (tx : @& Tx) (sql : @& String) (params : @& Array FfiParam) :
  IO (Array (Array (String × FfiValue)))

@[extern "sqlx_pg_tx_execute"]
private opaque txExecuteRaw (tx : @& Tx) (sql : @& String) (params : @& Array FfiParam) : IO UInt64

@[extern "sqlx_pg_tx_commit"]
private opaque txCommitRaw (tx : @& Tx) : IO Unit

@[extern "sqlx_pg_tx_rollback"]
private opaque txRollbackRaw (tx : @& Tx) : IO Unit

/-- Open a PostgreSQL connection pool. -/
public def connect (databaseUrl : String) (config : PoolConfig := {}) : IO Pool :=
  connectRaw databaseUrl config.maxConnections config.minConnections config.acquireTimeoutMs config.idleTimeoutMs

/-- Close a PostgreSQL connection pool. -/
public def Pool.close (pool : Pool) : IO Unit :=
  poolCloseRaw pool

/-- Open a pool, run `f`, and close the pool even if `f` throws. -/
public def withPool (databaseUrl : String) (f : Pool → IO α) (config : PoolConfig := {}) : IO α := do
  let pool ← connect databaseUrl config
  try
    f pool
  finally
    pool.close

/-- Execute a parameterized PostgreSQL query and return typed `SqlRow`s. -/
public def Pool.query (pool : Pool) (sql : String)
    (params : Array AppFrame.Postgres.SqlParam := #[]) : IO (Array AppFrame.Postgres.SqlRow) := do
  let raw ← queryRaw pool sql (encodeParams params)
  decodeRows raw

/-- Execute a parameterized PostgreSQL statement and return the number of affected rows. -/
public def Pool.execute (pool : Pool) (sql : String)
    (params : Array AppFrame.Postgres.SqlParam := #[]) : IO UInt64 :=
  executeRaw pool sql (encodeParams params)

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
    (params : Array AppFrame.Postgres.SqlParam := #[]) : IO (Array AppFrame.Postgres.SqlRow) := do
  match self.inner with
  | .pool p => p.query sql params
  | .tx t _ =>
    let raw ← txQueryRaw t sql (encodeParams params)
    decodeRows raw

/-- Execute a parameterized PostgreSQL statement and return affected rows. -/
public def TxNestable.execute (self : TxNestable) (sql : String)
    (params : Array AppFrame.Postgres.SqlParam := #[]) : IO UInt64 :=
  match self.inner with
  | .pool p => p.execute sql params
  | .tx t _ => txExecuteRaw t sql (encodeParams params)

/-- Run `f` inside a PostgreSQL transaction, committing if `f` returns `(true, res)` or rolling back if `(false, res)` or on error. -/
public def Pool.withTxIf (pool : Pool) (f : TxNestable → IO (Bool × α)) : IO α := do
  let tx ← txBeginRaw pool
  try
    let (shouldCommit, res) ← f { inner := .tx tx 0 }
    if shouldCommit then
      txCommitRaw tx
    else
      txRollbackRaw tx
    return res
  catch e =>
    try txRollbackRaw tx catch _ => pure ()
    throw e

/-- Run `f` inside a PostgreSQL transaction, committing on success or rolling back on error. -/
public def Pool.withTx (pool : Pool) (f : TxNestable → IO α) : IO α :=
  pool.withTxIf fun tx => do
    let res ← f tx
    return (true, res)

private def Tx.exec (tx : Tx) (sql : String) : IO Unit :=
  discard <| txExecuteRaw tx sql #[]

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

end AppFrame.Runner.SQLx
