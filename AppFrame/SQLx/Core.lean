module

public import Std.Time
public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Transaction
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Transaction
import AppFrame.FFI.SQLx

namespace AppFrame.SQLx

open AppFrame.Sql
open AppFrame.Repository

/-- Structured classification of database driver errors across PostgreSQL and SQLite. -/
public inductive SqlErrorKind where
  | uniqueViolation
  | foreignKeyViolation
  | notNullViolation
  | checkViolation
  | busy
  | connection
  | other (code : Option String)
  deriving Repr, BEq, DecidableEq

/-- Structured database driver error returned across the SQLx FFI boundary. -/
public structure DriverError where
  backend : Backend
  kind : SqlErrorKind
  code : Option String := none
  detail : String
  deriving Repr, BEq

namespace DriverError

private def ofFFI (e : AppFrame.FFI.SQLx.FFIDriverError) : DriverError :=
  let backend := if e.backend == "sqlite" then Backend.sqlite else Backend.postgres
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

public def toString (e : DriverError) : String :=
  match e.code with
  | some c => s!"[{e.backend} {c}] {e.detail}"
  | none => s!"[{e.backend}] {e.detail}"

public instance : ToString DriverError where
  toString := DriverError.toString

end DriverError

/-- Backing representation of `Db`: the pool itself, or a transaction with its savepoint depth
and captured outer transaction UTC timestamp. -/
private inductive DbInner where
  | pool (pool : AppFrame.FFI.SQLx.Pool)
  | tx (tx : AppFrame.FFI.SQLx.Tx) (depth : Nat) (txTimestamp : Std.Time.Timestamp)

/-- Database handle: a connection pool or an active transaction for a specific `Target`. -/
public structure Db where
  /-- Read-only target backend and parameter bind budget of this handle. -/
  target : Target
  private inner : DbInner
  private clock : IO Std.Time.Timestamp
  private uuidV7Gen : IO String

public instance : Nonempty Db :=
  ⟨{ target := .postgres
     inner := .pool (Classical.choice inferInstance)
     clock := Std.Time.Timestamp.now
     uuidV7Gen := AppFrame.FFI.SQLx.uuidV7 }⟩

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

/-- Validate and normalize rows against `resultColumns` (checks aliases and decodes SQLite storage types). -/
private def normalizeRowsForResultCols (backend : Backend)
    (resultColumns : Array ResultColumn) (rows : Array SqlRow) : Except String (Array SqlRow) := do
  if resultColumns.isEmpty then
    return rows
  let mut out : Array SqlRow := Array.mkEmpty rows.size
  for row in rows do
    -- Reject duplicate output column aliases
    let mut seenNames : Array String := Array.mkEmpty row.columns.size
    for (name, _) in row.columns do
      if seenNames.contains name then
        throw s!"duplicate result column alias '{name}'"
      seenNames := seenNames.push name
    let mut normCols : Array (String × SqlValue) := Array.mkEmpty resultColumns.size
    for rc in resultColumns do
      let some rawVal := row.getRaw? rc.alias
        | throw s!"missing expected result column '{rc.alias}'"
      let normVal ← match backend with
        | .postgres =>
          if rawVal == .null && !rc.nullable then
            throw s!"unexpected SQL NULL for non-nullable column '{rc.alias}'"
          else
            pure rawVal
        | .sqlite =>
          match AppFrame.Sqlite.decodeStorageValue rawVal rc.sqlType rc.nullable with
          | .ok v => pure v
          | .error err => throw s!"column '{rc.alias}': {err}"
      normCols := normCols.push (rc.alias, normVal)
    out := out.push { columns := normCols }
  return out

private def validateUrlScheme (target : Target) (url : String) : Except String Unit :=
  match target.backend with
  | .postgres =>
    if url.startsWith "postgres://" || url.startsWith "postgresql://" then .ok ()
    else .error s!"PostgreSQL target requires a 'postgres://' or 'postgresql://' URL (got '{url}')"
  | .sqlite =>
    if url.startsWith "sqlite:" || url == ":memory:" then .ok ()
    else .error s!"SQLite target requires a 'sqlite:' or ':memory:' URL (got '{url}')"

/-- Open a database connection pool for `target`, run `f`, and close the pool even if `f` throws. -/
public def withPool (databaseUrl : String) (f : Db → IO α)
    (target : Target := .postgres) (config : PoolConfig := {}) : IO α := do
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
  let pool ← match poolRes with
    | .ok p => pure p
    | .error err => throw <| IO.userError (DriverError.ofFFI err).toString
  try
    f {
      target
      inner := .pool pool
      clock := config.clock
      uuidV7Gen := config.uuidV7Gen.getD AppFrame.FFI.SQLx.uuidV7
    }
  finally
    AppFrame.FFI.SQLx.poolClose pool

/-- Execute a parameterized query returning raw `SqlRow`s or a structured `DriverError`. -/
public def Db.queryRaw (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO (Except DriverError (Array SqlRow)) := do
  let ffiParams := encodeParams self.target.backend params
  let rawRes ← match self.inner with
    | .pool p => AppFrame.FFI.SQLx.query p sql ffiParams
    | .tx t _ _ => AppFrame.FFI.SQLx.txQuery t sql ffiParams
  match rawRes with
  | .error e => return .error (DriverError.ofFFI e)
  | .ok rawRows =>
    let rows ← decodeRawRows rawRows
    return .ok rows

/-- Execute a parameterized statement returning affected rows or a structured `DriverError`. -/
public def Db.executeRaw (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO (Except DriverError UInt64) := do
  let ffiParams := encodeParams self.target.backend params
  let res ← match self.inner with
    | .pool p => AppFrame.FFI.SQLx.execute p sql ffiParams
    | .tx t _ _ => AppFrame.FFI.SQLx.txExecute t sql ffiParams
  return res.mapError DriverError.ofFFI

/-- Execute a parameterized query returning native storage `SqlRow`s (dialect-specific escape hatch). -/
public def Db.query (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO (Array SqlRow) := do
  match ← self.queryRaw sql params with
  | .ok rows => return rows
  | .error err => throw <| IO.userError err.toString

/-- Execute a parameterized statement returning the number of affected rows. -/
public def Db.execute (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO UInt64 := do
  match ← self.executeRaw sql params with
  | .ok n => return n
  | .error err => throw <| IO.userError err.toString

/-- Execute a parameterized query and normalize result columns according to `resultColumns`. -/
public def Db.queryTyped (self : Db) (sql : String)
    (params : Array SqlValue := #[]) (resultColumns : Array ResultColumn := #[]) :
    IO (Array SqlRow) := do
  if params.size > self.target.bindBudget then
    throw <| IO.userError (PlanError.bindBudgetExceeded self.target.backend params.size self.target.bindBudget).toString
  let rows ← self.query sql params
  match normalizeRowsForResultCols self.target.backend resultColumns rows with
  | .ok norm => return norm
  | .error err => throw <| IO.userError err

/-- Execute a compiled `Statement` (resolving constant binds) and normalize result columns. -/
public def Db.queryStatement (self : Db) (stmt : Statement) : IO (Array SqlRow) := do
  let params ← match stmt.resolveBinds #[] with
    | .ok ps => pure ps
    | .error err => throw <| IO.userError err
  self.queryTyped stmt.sql params stmt.resultColumns

/-- Execute a compiled `Statement` returning `Except DriverError (Except String (Array SqlRow))`
so callers can distinguish driver failures from result-decoding failures. -/
public def Db.queryStatementRaw (self : Db) (stmt : Statement) (slotValues : Array SqlValue := #[]) :
    IO (Except DriverError (Except String (Array SqlRow))) := do
  let params ← match stmt.resolveBinds slotValues with
    | .ok ps => pure ps
    | .error err => return .ok (.error err)
  if params.size > self.target.bindBudget then
    return .ok (.error (PlanError.bindBudgetExceeded self.target.backend params.size self.target.bindBudget).toString)
  match ← self.queryRaw stmt.sql params with
  | .error derr => return .error derr
  | .ok rows =>
    return .ok (normalizeRowsForResultCols self.target.backend stmt.resultColumns rows)

private def savepointSql (backend : Backend) (name : String) : String :=
  match backend with
  | .postgres => AppFrame.Postgres.Transaction.savepointSql name
  | .sqlite => AppFrame.Sqlite.Transaction.savepointSql name

private def releaseSavepointSql (backend : Backend) (name : String) : String :=
  match backend with
  | .postgres => AppFrame.Postgres.Transaction.releaseSavepointSql name
  | .sqlite => AppFrame.Sqlite.Transaction.releaseSavepointSql name

private def rollbackToSavepointSql (backend : Backend) (name : String) : String :=
  match backend with
  | .postgres => AppFrame.Postgres.Transaction.rollbackToSavepointSql name
  | .sqlite => AppFrame.Sqlite.Transaction.rollbackToSavepointSql name

private def runTxControlRaw (tx : AppFrame.FFI.SQLx.Tx) (sql : String) :
    IO (Except DriverError Unit) := do
  match ← AppFrame.FFI.SQLx.txExecute tx sql #[] with
  | .ok _ => return .ok ()
  | .error err => return .error (DriverError.ofFFI err)

/-- Structured variant of `Db.withTxIf` that preserves `DriverError` on begin, commit, rollback,
and savepoint statements (so callers can distinguish `SqlErrorKind.busy` on `BEGIN IMMEDIATE`). -/
public def Db.withTxIfRaw (self : Db) (f : Db → IO (Bool × α)) : IO (Except DriverError α) := do
  match self.inner with
  | .pool p =>
    let tx ← match ← AppFrame.FFI.SQLx.txBegin p with
      | .ok t => pure t
      | .error err => return .error (DriverError.ofFFI err)
    let txTs ← try
      self.clock
    catch e =>
      let _ ← AppFrame.FFI.SQLx.txRollback tx
      throw e
    try
      let (shouldCommit, res) ← f { self with inner := .tx tx 0 txTs }
      if shouldCommit then
        match ← AppFrame.FFI.SQLx.txCommit tx with
        | .ok () => return .ok res
        | .error err => return .error (DriverError.ofFFI err)
      else
        match ← AppFrame.FFI.SQLx.txRollback tx with
        | .ok () => return .ok res
        | .error err => return .error (DriverError.ofFFI err)
    catch e =>
      let _ ← AppFrame.FFI.SQLx.txRollback tx
      throw e
  | .tx t depth txTs =>
    let nextDepth := depth + 1
    let sp := s!"sp_{nextDepth}"
    if let .error err := ← runTxControlRaw t (savepointSql self.target.backend sp) then
      return .error err
    try
      let (shouldCommit, res) ← f { self with inner := .tx t nextDepth txTs }
      if shouldCommit then
        if let .error err := ← runTxControlRaw t (releaseSavepointSql self.target.backend sp) then
          return .error err
        return .ok res
      else
        if let .error err := ← runTxControlRaw t (rollbackToSavepointSql self.target.backend sp) then
          return .error err
        if let .error err := ← runTxControlRaw t (releaseSavepointSql self.target.backend sp) then
          return .error err
        return .ok res
    catch e =>
      let _ ← runTxControlRaw t (rollbackToSavepointSql self.target.backend sp)
      let _ ← runTxControlRaw t (releaseSavepointSql self.target.backend sp)
      throw e

/-- Run `f` inside a database transaction (`BEGIN` on PostgreSQL, `BEGIN IMMEDIATE` on SQLite),
or inside a nested `SAVEPOINT` when `self` is already transactional.
Captures a single UTC timestamp at outer transaction start and propagates it into nested savepoints. -/
public def Db.withTxIf (self : Db) (f : Db → IO (Bool × α)) : IO α := do
  match ← self.withTxIfRaw f with
  | .ok res => return res
  | .error err => throw <| IO.userError err.toString

/-- Run `f` inside a transaction, or a nested `SAVEPOINT` when `self` is already transactional. -/
public def Db.withTx (self : Db) (f : Db → IO α) : IO α :=
  self.withTxIf fun db => do
    let res ← f db
    return (true, res)

/-- Outcome of executing a `WritePlan α` through `Db.executeWritePlan`. -/
public inductive WriteExecError where
  | planError (err : PlanError)
  | defaultGenerationFailed (model : String) (field : String) (rowIndex : Nat) (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | driverError (err : DriverError)
  | decodeError (detail : String)
  deriving Repr, BEq

private def attachTag (tag? : Option RowTag) (rows : Array SqlRow) : Array SqlRow :=
  match tag? with
  | none => rows
  | some tag => rows.map fun r => { columns := r.columns.push (tag.column, tag.value) }

private def fillGenSlots (db : Db) (txTs : Std.Time.Timestamp)
    (slots : Array GenSlot) (resolver : DefaultResolver) :
    IO (Except WriteExecError (Array SqlValue)) := do
  let mut values : Array SqlValue := Array.mkEmpty slots.size
  for slot in slots do
    let valRes : Except String SqlValue ← match slot.source with
      | .now => pure (.ok (toSqlValue txTs))
      | .uuidV7 =>
        try
          let u ← db.uuidV7Gen
          pure (.ok (.uuid u.toLower))
        catch e =>
          pure (.error (toString e))
      | .app _ =>
        match resolver db.target.backend slot.colIndex with
        | none =>
          pure (.error s!"no runtime default resolver registered for {slot.modelName}.{slot.fieldName} on {db.target.backend.displayName}")
        | some action =>
          try
            let v ← action
            pure (.ok v)
          catch e =>
            pure (.error (toString e))
      | other =>
        pure (.error s!"unexpected application generation source '{reprStr other}'")
    match valRes with
    | .error detail =>
      return .error (.defaultGenerationFailed slot.modelName slot.fieldName slot.rowIndex detail)
    | .ok v =>
      if v == .null then
        return .error (.defaultGenerationFailed slot.modelName slot.fieldName slot.rowIndex
          "generator returned SQL NULL")
      if !v.matchesKind slot.sqlType then
        return .error (.defaultGenerationFailed slot.modelName slot.fieldName slot.rowIndex
          s!"generator returned {v.kindName}, expected {slot.sqlType}")
      values := values.push v
  return .ok values

private def findMissingOrdinals {α : Type} (plan : WritePlan α)
    (collected : Array (Option Nat × SqlRow)) (explicitMissed : Array Nat) :
    Except String (Array Nat) := do
  if !explicitMissed.isEmpty then
    return explicitMissed
  match plan.extractRowKey? with
  | none => return #[]
  | some extractKey =>
    let mut returnedKeys : Array String := Array.mkEmpty collected.size
    for (_, row) in collected do
      let k ← extractKey row
      returnedKeys := returnedKeys.push k
    let mut missing : Array Nat := #[]
    for idx in [:plan.expectedKeys.size] do
      let ek := plan.expectedKeys[idx]!
      if !returnedKeys.contains ek then
        missing := missing.push idx
    return missing

/-- Execute a compiled `WritePlan α` atomically inside one `withTxIf`.
Checks target/budget before invoking generators, fills slots in order, runs all steps,
diagnoses missed rows if versioned, decodes results, and commits only on full success. -/
public def Db.executeWritePlan {α : Type} (self : Db) (plan : WritePlan α) :
    IO (Except WriteExecError (Array α)) := do
  if plan.target.backend != self.target.backend then
    return .error (.planError (.targetMismatch plan.target.backend self.target.backend))
  if plan.target.bindBudget > self.target.bindBudget then
    return .error (.planError (.bindBudgetExceeded self.target.backend plan.target.bindBudget self.target.bindBudget))

  let txRes ← self.withTxIfRaw fun txDb => do
    let txTs := match txDb.inner with
      | .tx _ _ ts => ts
      | .pool _ => Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
    -- 1. Fill generation slots sequentially in (rowIndex, colIndex) order
    let slotVals ← match ← fillGenSlots txDb txTs plan.slots plan.defaultResolver with
      | .ok vs => pure vs
      | .error err => return (false, .error err)

    -- 2. Execute write steps
    let mut collected : Array (Option Nat × SqlRow) := Array.mkEmpty plan.expectedCount
    let mut explicitMissed : Array Nat := #[]
    for step in plan.steps do
      match step with
      | .statement stmt rowIdx? tag? =>
        match ← txDb.queryStatementRaw stmt slotVals with
        | .error derr => return (false, .error (.driverError derr))
        | .ok (.error decErr) => return (false, .error (.decodeError decErr))
        | .ok (.ok rows) =>
          let tagged := attachTag tag? rows
          if tagged.isEmpty then
            if let some rIdx := rowIdx? then
              explicitMissed := explicitMissed.push rIdx
          else
            for r in tagged do
              collected := collected.push (rowIdx?, r)
      | .conditional first firstTag? fallback fallbackTag? rowIdx? =>
        match ← txDb.queryStatementRaw first slotVals with
        | .error derr => return (false, .error (.driverError derr))
        | .ok (.error decErr) => return (false, .error (.decodeError decErr))
        | .ok (.ok rows1) =>
          if !rows1.isEmpty then
            for r in attachTag firstTag? rows1 do
              collected := collected.push (rowIdx?, r)
          else
            match ← txDb.queryStatementRaw fallback slotVals with
            | .error derr => return (false, .error (.driverError derr))
            | .ok (.error decErr) => return (false, .error (.decodeError decErr))
            | .ok (.ok rows2) =>
              if rows2.isEmpty then
                if let some rIdx := rowIdx? then
                  explicitMissed := explicitMissed.push rIdx
              else
                for r in attachTag fallbackTag? rows2 do
                  collected := collected.push (rowIdx?, r)

    -- 3. Check for missed rows and run scoped diagnostics if versioned
    if collected.size < plan.expectedCount then
      let missingOrdinals ← match findMissingOrdinals plan collected explicitMissed with
        | .ok ms => pure ms
        | .error decErr => return (false, .error (.decodeError decErr))
      let missingKeyStrs := missingOrdinals.filterMap fun idx => plan.expectedKeys[idx]?
      let detail := if missingKeyStrs.isEmpty then
        s!"expected {plan.expectedCount} rows, got {collected.size}"
      else
        ", ".intercalate missingKeyStrs.toList
      if plan.hasVersionCheck then
        if let some diagFn := plan.diagnostics? then
          match diagFn missingOrdinals with
          | .error pe => return (false, .error (.planError pe))
          | .ok diagStmts =>
            let mut anyExists := false
            for dstmt in diagStmts do
              match ← txDb.queryStatementRaw dstmt #[] with
              | .error derr => return (false, .error (.driverError derr))
              | .ok (.error decErr) => return (false, .error (.decodeError decErr))
              | .ok (.ok drows) =>
                if !drows.isEmpty then
                  anyExists := true
            if anyExists then
              return (false, .error (.versionConflict detail))
      return (false, .error (.notFound detail))

    -- 4. Decode and reconstruct result order inside transaction
    match plan.decodeResult collected with
    | .ok decoded => return (true, .ok decoded)
    | .error decErr => return (false, .error (.decodeError decErr))
  match txRes with
  | .ok inner => return inner
  | .error derr => return .error (.driverError derr)

end AppFrame.SQLx
