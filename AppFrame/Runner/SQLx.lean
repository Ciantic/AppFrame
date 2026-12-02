module

public import Lean.Data.Json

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

/-- Typed bind parameter for parameterized PostgreSQL queries. -/
public inductive SqlParam where
  | null
  | bool (v : Bool)
  | int32 (v : Int32)
  | int64 (v : Int64)
  | float64 (v : Float)
  | text (v : String)
  | uuid (v : String)
  | timestamptz (v : String)
  | jsonb (v : Lean.Json)
  deriving BEq

namespace SqlParam

public def toJson : SqlParam → Lean.Json
  | .null => Lean.Json.mkObj [("t", Lean.Json.str "null")]
  | .bool v => Lean.Json.mkObj [("t", Lean.Json.str "bool"), ("v", Lean.Json.bool v)]
  | .int32 v => Lean.Json.mkObj [("t", Lean.Json.str "int32"), ("v", Lean.toJson v.toInt)]
  | .int64 v => Lean.Json.mkObj [("t", Lean.Json.str "int64"), ("v", Lean.toJson v.toInt)]
  | .float64 v => Lean.Json.mkObj [("t", Lean.Json.str "float64"), ("v", Lean.toJson v)]
  | .text v => Lean.Json.mkObj [("t", Lean.Json.str "text"), ("v", Lean.Json.str v)]
  | .uuid v => Lean.Json.mkObj [("t", Lean.Json.str "uuid"), ("v", Lean.Json.str v)]
  | .timestamptz v => Lean.Json.mkObj [("t", Lean.Json.str "timestamptz"), ("v", Lean.Json.str v)]
  | .jsonb v => Lean.Json.mkObj [("t", Lean.Json.str "jsonb"), ("v", v)]

public instance : Lean.ToJson SqlParam where
  toJson := toJson

end SqlParam

private def encodeParams (params : Array SqlParam) : String :=
  params.map SqlParam.toJson |> Lean.Json.arr |>.compress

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
private opaque queryRaw (pool : @& Pool) (sql : @& String) (paramsJson : @& String) : IO String

@[extern "sqlx_pg_execute"]
private opaque executeRaw (pool : @& Pool) (sql : @& String) (paramsJson : @& String) : IO UInt64

@[extern "sqlx_pg_tx_begin"]
private opaque txBeginRaw (pool : @& Pool) : IO Tx

@[extern "sqlx_pg_tx_query"]
private opaque txQueryRaw (tx : @& Tx) (sql : @& String) (paramsJson : @& String) : IO String

@[extern "sqlx_pg_tx_execute"]
private opaque txExecuteRaw (tx : @& Tx) (sql : @& String) (paramsJson : @& String) : IO UInt64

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

/-- Execute a parameterized PostgreSQL query and return rows as a JSON array string. -/
public def Pool.query (pool : Pool) (sql : String) (params : Array SqlParam := #[]) : IO String :=
  queryRaw pool sql (encodeParams params)

/-- Execute a parameterized PostgreSQL statement and return the number of affected rows. -/
public def Pool.execute (pool : Pool) (sql : String) (params : Array SqlParam := #[]) : IO UInt64 :=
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

/-- Execute a parameterized PostgreSQL query and return rows as JSON. -/
public def TxNestable.query (self : TxNestable) (sql : String) (params : Array SqlParam := #[]) : IO String :=
  match self.inner with
  | .pool p => p.query sql params
  | .tx t _ => txQueryRaw t sql (encodeParams params)

/-- Execute a parameterized PostgreSQL statement and return affected rows. -/
public def TxNestable.execute (self : TxNestable) (sql : String) (params : Array SqlParam := #[]) : IO UInt64 :=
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
  discard <| txExecuteRaw tx sql "[]"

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
