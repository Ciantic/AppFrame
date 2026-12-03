module

namespace AppFrame.FFI.SQLx

private opaque PoolPointed : NonemptyType

/-- Opaque handle to a PostgreSQL connection pool managed by `sqlx`. -/
public def Pool : Type := PoolPointed.type

public instance : Nonempty Pool := PoolPointed.property

private opaque TxPointed : NonemptyType

/-- Opaque handle to a PostgreSQL transaction managed by `sqlx`. -/
public def Tx : Type := TxPointed.type

public instance : Nonempty Tx := TxPointed.property

/-- FFI transport representation of `SqlParam` (JSON/JSONB carried as compressed JSON string). -/
public inductive FFISqlParam where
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
public inductive FFISqlValue where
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
  | array (v : Array FFISqlValue)

@[extern "sqlx_pg_connect"]
public opaque connect
  (databaseUrl : @& String)
  (maxConnections : UInt32)
  (minConnections : UInt32)
  (acquireTimeoutMs : UInt64)
  (idleTimeoutMs : UInt64) : IO Pool

@[extern "sqlx_pg_pool_close"]
public opaque poolClose (pool : @& Pool) : IO Unit

@[extern "sqlx_pg_query"]
public opaque query (pool : @& Pool) (sql : @& String) (params : @& Array FFISqlParam) :
  IO (Array (Array (String × FFISqlValue)))

@[extern "sqlx_pg_execute"]
public opaque execute (pool : @& Pool) (sql : @& String) (params : @& Array FFISqlParam) : IO UInt64

@[extern "sqlx_pg_tx_begin"]
public opaque txBegin (pool : @& Pool) : IO Tx

@[extern "sqlx_pg_tx_query"]
public opaque txQuery (tx : @& Tx) (sql : @& String) (params : @& Array FFISqlParam) :
  IO (Array (Array (String × FFISqlValue)))

@[extern "sqlx_pg_tx_execute"]
public opaque txExecute (tx : @& Tx) (sql : @& String) (params : @& Array FFISqlParam) : IO UInt64

@[extern "sqlx_pg_tx_commit"]
public opaque txCommit (tx : @& Tx) : IO Unit

@[extern "sqlx_pg_tx_rollback"]
public opaque txRollback (tx : @& Tx) : IO Unit

end AppFrame.FFI.SQLx
