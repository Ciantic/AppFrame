module

namespace AppFrame.FFI.SQLx

private opaque PoolPointed : NonemptyType

/-- Opaque handle to a connection pool managed by `sqlx` (PostgreSQL or SQLite). -/
public def Pool : Type := PoolPointed.type

public instance : Nonempty Pool := PoolPointed.property

private opaque TxPointed : NonemptyType

/-- Opaque handle to an active database transaction managed by `sqlx`. -/
public def Tx : Type := TxPointed.type

public instance : Nonempty Tx := TxPointed.property

/-- Structured driver error returned across the SQLx FFI boundary. -/
public structure FFIDriverError where
  backend : String
  category : String
  code : String
  detail : String
  deriving Repr, BEq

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
  | array (elemType : String) (v : Array FFISqlValue)

public instance : Inhabited FFISqlValue := ⟨.null⟩

@[extern "sqlx_uuid_v7"]
public opaque uuidV7 : IO String

@[extern "sqlx_pg_connect"]
public opaque pgConnect
  (databaseUrl : @& String)
  (maxConnections : UInt32)
  (minConnections : UInt32)
  (acquireTimeoutMs : UInt64)
  (idleTimeoutMs : UInt64)
  (connectLazy : Bool) : IO (Except FFIDriverError Pool)

@[extern "sqlx_sqlite_connect"]
public opaque sqliteConnect
  (databaseUrl : @& String)
  (maxConnections : UInt32)
  (minConnections : UInt32)
  (acquireTimeoutMs : UInt64)
  (idleTimeoutMs : UInt64)
  (busyTimeoutMs : UInt64)
  (createIfMissing : Bool) : IO (Except FFIDriverError Pool)

@[extern "sqlx_pool_close"]
public opaque poolClose (pool : @& Pool) : IO Unit

@[extern "sqlx_query"]
public opaque query (pool : @& Pool) (sql : @& String) (params : @& Array FFISqlValue) :
  IO (Except FFIDriverError (Array (Array (String × FFISqlValue))))

@[extern "sqlx_execute"]
public opaque execute (pool : @& Pool) (sql : @& String) (params : @& Array FFISqlValue) :
  IO (Except FFIDriverError UInt64)

@[extern "sqlx_tx_begin"]
public opaque txBegin (pool : @& Pool) : IO (Except FFIDriverError Tx)

@[extern "sqlx_tx_query"]
public opaque txQuery (tx : @& Tx) (sql : @& String) (params : @& Array FFISqlValue) :
  IO (Except FFIDriverError (Array (Array (String × FFISqlValue))))

@[extern "sqlx_tx_execute"]
public opaque txExecute (tx : @& Tx) (sql : @& String) (params : @& Array FFISqlValue) :
  IO (Except FFIDriverError UInt64)

@[extern "sqlx_tx_commit"]
public opaque txCommit (tx : @& Tx) : IO (Except FFIDriverError Unit)

@[extern "sqlx_tx_rollback"]
public opaque txRollback (tx : @& Tx) : IO (Except FFIDriverError Unit)

end AppFrame.FFI.SQLx
