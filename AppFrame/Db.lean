module

public import AppFrame.Dialect

namespace AppFrame

open AppFrame.Sql
open AppFrame.Repository

/-- Structured classification of database driver errors. -/
public inductive SqlErrorKind where
  | uniqueViolation
  | foreignKeyViolation
  | notNullViolation
  | checkViolation
  | busy
  | connection
  | other (code : Option String)
  deriving Repr, BEq, DecidableEq

/-- Driver failure with a portable category and optional native code. -/
public structure DriverError where
  backend : Backend
  kind : SqlErrorKind
  code : Option String := none
  detail : String
  deriving Repr, BEq

namespace DriverError

public def toString (e : DriverError) : String :=
  match e.code with
  | some c => s!"[{e.backend} {c}] {e.detail}"
  | none => s!"[{e.backend}] {e.detail}"

public instance : ToString DriverError where
  toString := DriverError.toString

end DriverError

/-- A pool or transaction's native SQL operations. -/
public structure Session where
  query : String → Array SqlValue → IO (Except DriverError (Array SqlRow))
  execute : String → Array SqlValue → IO (Except DriverError UInt64)

/-- All callbacks must use the same pinned connection until commit or rollback. -/
public structure Transaction extends Session where
  commit : IO (Except DriverError Unit)
  rollback : IO (Except DriverError Unit)
  savepoint : String → IO (Except DriverError Unit)
  release : String → IO (Except DriverError Unit)
  rollbackTo : String → IO (Except DriverError Unit)

/-- The adapter owns resource lifetime and supplies a session for each new transaction. -/
public structure Driver extends Session where
  beginTx : IO (Except DriverError Transaction)
  clock : IO Std.Time.Timestamp := Std.Time.Timestamp.now
  uuidV7Gen : IO String := throw (IO.userError "UUIDv7 generator unavailable")

private inductive DbInner where
  | pool (driver : Driver)
  | tx (tx : Transaction) (depth : Nat) (txTimestamp : Std.Time.Timestamp)

public structure Db where
  private mk ::
  target : Dialect
  private inner : DbInner
  private clock : IO Std.Time.Timestamp
  private uuidV7Gen : IO String

/-- Pair a compiler with a compatible driver. The caller manages the lifetime of the pool. -/
public def Db.ofDriver (target : Dialect) (driver : Driver) : Db :=
  ⟨target, .pool driver, driver.clock, driver.uuidV7Gen⟩

private def Db.session (db : Db) : Session :=
  match db.inner with
  | .pool driver => driver.toSession
  | .tx tx _ _ => tx.toSession

/-- Validate and normalize rows against `resultColumns`. -/
private def normalizeRowsForResultCols (dialect : Dialect)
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
      let normVal ← (dialect.decodeStorage rawVal rc.sqlType rc.nullable).mapError
        fun err => s!"column '{rc.alias}': {err}"
      normCols := normCols.push (rc.alias, normVal)
    out := out.push { columns := normCols }
  return out

/-- Execute a parameterized query returning raw `SqlRow`s or a structured `DriverError`. -/
public def Db.queryRaw (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO (Except DriverError (Array SqlRow)) := do
  self.session.query sql params

/-- Execute a parameterized statement returning affected rows or a structured `DriverError`. -/
public def Db.executeRaw (self : Db) (sql : String)
    (params : Array SqlValue := #[]) : IO (Except DriverError UInt64) := do
  self.session.execute sql params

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
  match normalizeRowsForResultCols self.target resultColumns rows with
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
    return .ok (normalizeRowsForResultCols self.target stmt.resultColumns rows)

/-- Structured variant of `Db.withTxIf` that preserves `DriverError` on begin, commit, rollback,
and savepoint statements (so callers can distinguish `SqlErrorKind.busy` on `BEGIN IMMEDIATE`). -/
public def Db.withTxIfRaw (self : Db) (f : Db → IO (Bool × α)) : IO (Except DriverError α) := do
  match self.inner with
  | .pool p =>
    let tx ← match ← p.beginTx with
      | .ok t => pure t
      | .error err => return .error err
    let txTs ← try
      self.clock
    catch e =>
      let _ ← tx.rollback
      throw e
    try
      let (shouldCommit, res) ← f { self with inner := .tx tx 0 txTs }
      if shouldCommit then
        match ← tx.commit with
        | .ok () => return .ok res
        | .error err => return .error err
      else
        match ← tx.rollback with
        | .ok () => return .ok res
        | .error err => return .error err
    catch e =>
      let _ ← tx.rollback
      throw e
  | .tx t depth txTs =>
    let nextDepth := depth + 1
    let sp := s!"sp_{nextDepth}"
    if let .error err := ← t.savepoint sp then
      return .error err
    try
      let (shouldCommit, res) ← f { self with inner := .tx t nextDepth txTs }
      if shouldCommit then
        if let .error err := ← t.release sp then
          return .error err
        return .ok res
      else
        if let .error err := ← t.rollbackTo sp then
          return .error err
        if let .error err := ← t.release sp then
          return .error err
        return .ok res
    catch e =>
      let _ ← t.rollbackTo sp
      let _ ← t.release sp
      throw e

/-- Run `f` inside a database transaction,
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

end AppFrame
