import Lean.Data.Json

namespace SQLx

private opaque PoolPointed : NonemptyType
/-- Opaque handle to a PostgreSQL connection pool managed by `sqlx`. -/
def Pool : Type := PoolPointed.type
instance : Nonempty Pool := PoolPointed.property

private opaque TxPointed : NonemptyType
/-- Opaque handle to an active PostgreSQL transaction. -/
def Tx : Type := TxPointed.type
instance : Nonempty Tx := TxPointed.property

/-- Configuration options for opening a PostgreSQL connection pool. -/
structure PoolConfig where
  maxConnections : UInt32 := 5
  minConnections : UInt32 := 0
  acquireTimeoutMs : UInt64 := 30000
  idleTimeoutMs : UInt64 := 600000
  deriving Repr, BEq

/-- Typed bind parameter for parameterized PostgreSQL queries. -/
inductive SqlParam where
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

def toJson : SqlParam → Lean.Json
  | .null => Lean.Json.mkObj [("t", Lean.Json.str "null")]
  | .bool v => Lean.Json.mkObj [("t", Lean.Json.str "bool"), ("v", Lean.Json.bool v)]
  | .int32 v => Lean.Json.mkObj [("t", Lean.Json.str "int32"), ("v", Lean.toJson v.toInt)]
  | .int64 v => Lean.Json.mkObj [("t", Lean.Json.str "int64"), ("v", Lean.toJson v.toInt)]
  | .float64 v => Lean.Json.mkObj [("t", Lean.Json.str "float64"), ("v", Lean.toJson v)]
  | .text v => Lean.Json.mkObj [("t", Lean.Json.str "text"), ("v", Lean.Json.str v)]
  | .uuid v => Lean.Json.mkObj [("t", Lean.Json.str "uuid"), ("v", Lean.Json.str v)]
  | .timestamptz v => Lean.Json.mkObj [("t", Lean.Json.str "timestamptz"), ("v", Lean.Json.str v)]
  | .jsonb v => Lean.Json.mkObj [("t", Lean.Json.str "jsonb"), ("v", v)]

instance : Lean.ToJson SqlParam where
  toJson := toJson

end SqlParam

private def encodeParams (params : Array SqlParam) : String :=
  (Lean.Json.arr (params.map SqlParam.toJson)).compress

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
def connect (databaseUrl : String) (config : PoolConfig := {}) : IO Pool :=
  connectRaw databaseUrl config.maxConnections config.minConnections config.acquireTimeoutMs config.idleTimeoutMs

/-- Close a PostgreSQL connection pool. -/
def Pool.close (pool : Pool) : IO Unit :=
  poolCloseRaw pool

/-- Open a pool, run `f`, and close the pool even if `f` throws. -/
def withPool (databaseUrl : String) (f : Pool → IO α) (config : PoolConfig := {}) : IO α := do
  let pool ← connect databaseUrl config
  try
    f pool
  finally
    pool.close

/-- Execute a parameterized PostgreSQL query and return rows as a JSON array string. -/
def Pool.query (pool : Pool) (sql : String) (params : Array SqlParam := #[]) : IO String :=
  queryRaw pool sql (encodeParams params)

/-- Execute a parameterized PostgreSQL statement and return the number of affected rows. -/
def Pool.execute (pool : Pool) (sql : String) (params : Array SqlParam := #[]) : IO UInt64 :=
  executeRaw pool sql (encodeParams params)

/-- Begin a PostgreSQL transaction. -/
def Pool.begin (pool : Pool) : IO Tx :=
  txBeginRaw pool

/-- Execute a parameterized PostgreSQL query inside a transaction and return rows as JSON. -/
def Tx.query (tx : Tx) (sql : String) (params : Array SqlParam := #[]) : IO String :=
  txQueryRaw tx sql (encodeParams params)

/-- Execute a parameterized PostgreSQL statement inside a transaction and return affected rows. -/
def Tx.execute (tx : Tx) (sql : String) (params : Array SqlParam := #[]) : IO UInt64 :=
  txExecuteRaw tx sql (encodeParams params)

/-- Commit a PostgreSQL transaction. -/
def Tx.commit (tx : Tx) : IO Unit :=
  txCommitRaw tx

/-- Roll back a PostgreSQL transaction. -/
def Tx.rollback (tx : Tx) : IO Unit :=
  txRollbackRaw tx

/-- Run `f` inside a transaction, committing on success or rolling back on error. -/
def Pool.withTx (pool : Pool) (f : Tx → IO α) : IO α := do
  let tx ← pool.begin
  try
    let res ← f tx
    tx.commit
    return res
  catch e =>
    try tx.rollback catch _ => pure ()
    throw e

private inductive TxNestableInner where
  | pool (pool : Pool)
  | tx (tx : Tx) (depth : Nat)

/-- Opaque nestable transaction handle supporting lazy transactions and savepoints without exposing `commit`/`rollback`. -/
structure TxNestable where
  private inner : TxNestableInner

/-- Wrap a `Pool` as a lazy `TxNestable` that runs queries on the pool until `withTx` is called. -/
def TxNestable.fromPool (pool : Pool) : TxNestable :=
  { inner := .pool pool }

/-- Execute a parameterized PostgreSQL query and return rows as JSON. -/
def TxNestable.query (self : TxNestable) (sql : String) (params : Array SqlParam := #[]) : IO String :=
  match self.inner with
  | .pool p => p.query sql params
  | .tx t _ => t.query sql params

/-- Execute a parameterized PostgreSQL statement and return affected rows. -/
def TxNestable.execute (self : TxNestable) (sql : String) (params : Array SqlParam := #[]) : IO UInt64 :=
  match self.inner with
  | .pool p => p.execute sql params
  | .tx t _ => t.execute sql params

/-- Run `f` inside a transaction (if backed by a pool) or a nested PostgreSQL `SAVEPOINT` (if already in a transaction). -/
def TxNestable.withTx (self : TxNestable) (f : TxNestable → IO α) : IO α := do
  match self.inner with
  | .pool p =>
    p.withTx fun tx => f { inner := .tx tx 0 }
  | .tx t depth =>
    let nextDepth := depth + 1
    let sp := s!"sp_{nextDepth}"
    let _ ← t.execute s!"SAVEPOINT {sp}"
    try
      let res ← f { inner := .tx t nextDepth }
      let _ ← t.execute s!"RELEASE SAVEPOINT {sp}"
      return res
    catch e =>
      try
        let _ ← t.execute s!"ROLLBACK TO SAVEPOINT {sp}"
        let _ ← t.execute s!"RELEASE SAVEPOINT {sp}"
      catch _ => pure ()
      throw e

/-- Open a top-level PostgreSQL transaction as a `TxNestable`. -/
def Pool.withTxNestable (pool : Pool) (f : TxNestable → IO α) : IO α :=
  pool.withTx fun tx => f { inner := .tx tx 0 }

end SQLx
