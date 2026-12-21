module

import Lean.Data.Json
import AppFrame
import AppFrame.Planning
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
import AppFrame.SQLx
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Insertable.Api
import AppFrame.Repository.Patchable.Db
import AppFrame.Repository.Mergeable.Db
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Defaults

open AppFrame
open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.SQLx
open AppFrameTests.Harness
open AppFrameTests.DbHarness

-- Shared counter/control refs for deterministic app-generator tests.
initialize genLogRef : IO.Ref (Array String) ← IO.mkRef #[]
initialize genCounterRef : IO.Ref Nat ← IO.mkRef 0
initialize genFailAtRef : IO.Ref (Option Nat) ← IO.mkRef none

private def resetGenState (failAt : Option Nat := none) : IO Unit := do
  genLogRef.set #[]
  genCounterRef.set 0
  genFailAtRef.set failAt

public def nextToken : IO String := do
  let n ← genCounterRef.modifyGet fun c => (c + 1, c + 1)
  genLogRef.modify (·.push s!"token:{n}")
  match ← genFailAtRef.get with
  | some k =>
    if n == k then
      throw <| IO.userError s!"secret-generator-boom-{n}"
  | none => pure ()
  return s!"tok-{n}"

public def nextSample : IO String := do
  let n ← genCounterRef.modifyGet fun c => (c + 1, c + 1)
  genLogRef.modify (·.push s!"sample:{n}")
  return s!"samp-{n}"

public def nextReceiptTime : IO String := do
  let n ← genCounterRef.modifyGet fun c => (c + 1, c + 1)
  genLogRef.modify (·.push s!"receipt:{n}")
  return s!"rcpt-{n}"

private structure DefItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

@[db_default (token := app nextToken, optToken := app nextToken)]
private structure DefItem where
  id : DefItemId
  token : String
  optToken : Option String := none
  label : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, DbMergeable, BEq, Repr

@[db_default (
  receivedAt := byBackend (Backend.postgres := sql "clock_timestamp()::text", Backend.sqlite := app nextReceiptTime),
  sampledAt := app nextSample
)]
private structure DefReceipt where
  id : DefItemId
  receivedAt : String
  sampledAt : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

@[db_default (pgOnly := byBackend (Backend.postgres := sql "'pg-only'"))]
private structure DefPgOnly where
  id : DefItemId
  pgOnly : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure DefParent where
  id : DefItemId
  name : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure DefChildSetDefault where
  id : DefItemId
  parentId : DefItemId
  deriving BEq, Repr

@[db_relation]
private def defChildParentRel : Relations.Relation DefChildSetDefault DefParent :=
  { name := "parent"
    cardinality := .one
    joinColumns := [("parentId", "id")]
    foreignKey := some { onDelete := .setDefault } }

deriving instance DbTable for DefChildSetDefault

private structure DefClockItem where
  id : DefItemId
  label : String
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

private structure DefHttpState (b : Sql.Backend) where
  db : AppFrame.Db b
  deriving State.FromState

@[test "Pure planning, formatting, duplicate key, and empty patch never invoke app generators."]
public def testZeroGeneratorCallsOffline : IO Unit := do
  resetGenState
  let item1 : Insertable.Insert .postgres DefItem := { label := "a" }
  let item2 : Insertable.Insert .postgres DefItem := { label := "b" }

  let pgPlan ← IO.ofExcept <| (Planning.planInsert (M := DefItem) Dialect.postgres #[item1, item2]).mapError (IO.userError ∘ toString)
  assertEq "PostgreSQL batch uses one statement" pgPlan.statements.length 1
  assertTrue "PostgreSQL packs rows with UNNEST" (pgPlan.sql.contains "unnest(")
  let _ := pgPlan.format
  let _ := pgPlan.statements
  assertEq "zero calls after planInsert on postgres" (← genLogRef.get).size 0

  let sqPlan ← IO.ofExcept <| (Planning.planInsert (M := DefItem) Dialect.sqlite #[item1, item2]).mapError (IO.userError ∘ toString)
  assertEq "SQLite emits one statement per row" sqPlan.statements.length 2
  assertTrue "SQLite inserts use scalar binds" (sqPlan.statements.all (·.sql.contains "VALUES"))
  let _ := sqPlan.format
  let _ := sqPlan.statements
  assertEq "zero calls after planInsert on sqlite" (← genLogRef.get).size 0

  -- Duplicate supplied key rejects before execution with 0 calls
  let fixedId : DefItemId := ⟨⟨"01950000-0000-7000-8000-000000000011"⟩⟩
  let dupItem : Insertable.Insert .sqlite DefItem := { id := .present fixedId, label := "dup" }
  match Planning.planInsert (M := DefItem) .sqlite #[dupItem, dupItem] with
  | .error (.duplicateKey _) => pure ()
  | other => throw <| IO.userError s!"expected duplicateKey, got {other.isOk}"
  assertEq "zero calls on duplicateKey" (← genLogRef.get).size 0

  -- Empty patch rejects before execution with 0 calls
  let emptyPatchItem : Patchable.Patch .sqlite DefItem := { id := fixedId }
  match Planning.planPatch (M := DefItem) .sqlite #[emptyPatchItem] with
  | .error (.emptyPatch _) => pure ()
  | other => throw <| IO.userError s!"expected emptyPatch, got {other.isOk}"
  assertEq "zero calls on emptyPatch" (← genLogRef.get).size 0

@[test "Missing backend branch and ON DELETE SET DEFAULT with app-generated default are rejected before execution."]
public def testMissingBranchAndSetDefaultRejected : IO Unit := do
  -- DefPgOnly has no SQLite branch for `pgOnly`
  match Planning.emitSchemaStatements .sqlite [Sql.Table.schema (b := .sqlite) DefPgOnly] with
  | .error (.missingDefault .sqlite "def_pg_onlies" "pgOnly") => pure ()
  | other => throw <| IO.userError s!"expected missingDefault(sqlite, def_pg_onlies, pgOnly), got {repr other}"

  let pgOnlyItem : Insertable.Insert .sqlite DefPgOnly := {}
  match Planning.planInsert (M := DefPgOnly) .sqlite #[pgOnlyItem] with
  | .error (.planError (.missingDefault .sqlite "DefPgOnly" "pgOnly")) => pure ()
  | other => throw <| IO.userError s!"expected planError missingDefault, got {other.isOk}"

  -- ON DELETE SET DEFAULT on SQLite with app-generated default (`parentId` has `DefItemId` which is `uuidV7` = app-gen on SQLite; wait: FK columns don't inherit type defaults, so test an explicit `@[db_default (parentId := uuidV7)]`!)
  -- First verify FK does NOT inherit type default from `DefItemId`!
  let childSchema := Sql.Table.schema (b := .sqlite) DefChildSetDefault
  let idCol? := childSchema.columns.find? (·.name == "id")
  let parentCol? := childSchema.columns.find? (·.name == "parentId")
  assertEq "PK id inherits uuidV7 default" (idCol?.bind (·.defaultSpec)) (some (.common .uuidV7))
  assertEq "FK parentId does NOT inherit uuidV7 default" (parentCol?.bind (·.defaultSpec)) none

  -- Explicit app-generated default on an ON DELETE SET DEFAULT FK column must be rejected on SQLite
  let badSchema : TableSchema := {
    childSchema with
    columns := childSchema.columns.map fun c =>
      if c.name == "parentId" then { c with defaultSpec := some (.common .uuidV7) } else c
  }
  match Planning.emitSchemaStatements .sqlite [badSchema] with
  | .error (.unsupportedFeature .sqlite "ON DELETE SET DEFAULT" detail) =>
    assertTrue "error mentions column" (detail.contains "parentId")
  | other => throw <| IO.userError s!"expected unsupportedFeature for ON DELETE SET DEFAULT, got {repr other}"

section
variable {b : Sql.Backend}
  [Sql.SqlColumn b Primitives.UuidV7]
  [Sql.SqlColumn b String]
  [Sql.SqlColumn b Int64]
  [Sql.SqlColumn b Bool]
  [Sql.SqlColumn b Std.Time.Timestamp]

private def runMixedBatchOrderAndPlanReuse (db : Db b) : IO Unit := do
  resetTables db [Sql.Table.schema (b := b) DefItem]
  resetGenState

  -- Row 0: both token & optToken omitted (2 calls: token, optToken)
  -- Row 1: token supplied, optToken explicit null (0 calls)
  -- Row 2: token omitted, optToken supplied (1 call: token)
  let batch : Array DefItem.Insert := #[
    { label := "r0" },
    { token := .present "supplied-1", optToken := .present none, label := "r1" },
    { optToken := .present (some "supplied-opt"), label := "r2" }
  ]
  let plan ← IO.ofExcept <| (Planning.planInsertReturning (M := DefItem) db.target batch).mapError (IO.userError ∘ toString)
  assertEq "zero calls during planning" (← genLogRef.get).size 0

  let rows1 ← match ← db.executeWritePlan plan.plan with
    | .ok rs => pure rs
    | .error e => throw <| IO.userError s!"first executeWritePlan failed: {repr e}"
  assertEq "exact 3 generator calls" (← genLogRef.get) #["token:1", "token:2", "token:3"]
  let #[r0, r1, r2] := rows1
    | throw <| IO.userError s!"expected 3 rows, got {rows1.size}"
  assertEq "row 0 token" r0.token "tok-1"
  assertEq "row 0 optToken" r0.optToken (some "tok-2")
  assertEq "row 1 token supplied" r1.token "supplied-1"
  assertEq "row 1 optToken explicit null" r1.optToken none
  assertEq "row 2 token" r2.token "tok-3"
  assertEq "row 2 optToken supplied" r2.optToken (some "supplied-opt")

  -- Reuse the exact same compiled plan a second time -> fresh values!
  let rows2 ← match ← db.executeWritePlan plan.plan with
    | .ok rs => pure rs
    | .error e => throw <| IO.userError s!"second executeWritePlan failed: {repr e}"
  assertEq "6 total calls after reuse" (← genLogRef.get).size 6
  let some r20 := rows2[0]? | throw <| IO.userError "expected row 0 in rows2"
  assertEq "reused row 0 got fresh token" r20.token "tok-4"
  assertTrue "reused row 0 got fresh id" (r20.id != r0.id)

private def runFailingGeneratorNoWriteAndSanitized500 (db : Db b) : IO Unit := do
  resetTables db [Sql.Table.schema (b := b) DefItem]
  resetGenState (failAt := some 3) -- fails on row 1's `token`

  let batch : Array DefItem.Insert := #[
    { label := "row0" },
    { label := "row1-boom" }
  ]
  match ← db.insert (M := DefItem) batch with
  | .error (.defaultGenerationFailed model field _ _) =>
    assertEq "failing model" model "DefItem"
    assertEq "failing field" field "token"
  | .error e => throw <| IO.userError s!"expected defaultGenerationFailed, got {e}"
  | .ok _ => throw <| IO.userError "expected defaultGenerationFailed, got ok"

  let countRows ← db.query "SELECT count(*) AS cnt FROM \"def_items\""
  expectCol b "zero rows written when generator fails" countRows[0]! "cnt" (0 : Int64)

  -- Via HTTP route: must return 500 without leaking exception text or generated value
  resetGenState (failAt := some 3)
  let route : Api.Route (DefHttpState b) _ ← match Insertable.Api.publicInsertRoute (b := b) DefItem "/api/def-items" (database := .single db.target) with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"route error: {e}"
  let ep := route.toHttpEndpoint?.get!
  let state : DefHttpState b := { db }
  let body := Lean.Json.arr #[
    Lean.Json.mkObj [("label", "row0")],
    Lean.Json.mkObj [("label", "row1-boom")]
  ] |>.compress
  let res ← ep.handler state { method := "POST", path := "/api/def-items", body }
  assertEq "failing generator HTTP status" res.status 500
  assertTrue "HTTP 500 does not leak exception text" (!(res.body.contains "secret-generator-boom"))
  assertTrue "HTTP 500 does not leak generated token" (!(res.body.contains "tok-1"))

private def runReceiptByBackendCallCounts (db : Db b) : IO Unit := do
  resetTables db [Sql.Table.schema (b := b) DefReceipt]
  resetGenState

  let batch : Array DefReceipt.Insert := #[
    {},
    { sampledAt := .present "manual-sample" },
    {}
  ]
  let rows ← match ← db.insertReturning (M := DefReceipt) batch with
    | .ok rs => pure rs
    | .error e => throw <| IO.userError s!"receipt insert failed: {e}"
  assertEq "3 receipts inserted" rows.size 3
  let some r1 := rows[1]? | throw <| IO.userError "missing row 1"
  assertEq "row 1 manual sampledAt preserved" r1.sampledAt "manual-sample"
  let calls := (← genLogRef.get).size
  match db.target.backend with
  | .postgres =>
    assertEq "Postgres invokes only sampledAt app generator (2 calls)" calls 2
  | .sqlite =>
    assertEq "SQLite invokes both receivedAt (3) and sampledAt (2) app generators (5 calls)" calls 5
    -- Direct SQL omission on required SQLite field fails (no DB DEFAULT emitted for app-gen)
    assertThrows "direct SQL omitting required SQLite app-gen field fails" do
      discard <| db.execute "INSERT INTO \"def_receipts\" (\"id\", \"sampledAt\") VALUES ($1, $2)"
        #[.text "01950000-0000-7000-8000-000000000999", .text "s"]
  | _ => throw (IO.userError "unexpected test dialect")

private def runUnversionedMergeDiscardsGeneratedOnUpdate (db : Db b) : IO Unit := do
  resetTables db [Sql.Table.schema (b := b) DefItem]
  resetGenState

  let fixedId : DefItemId := ⟨⟨"01950000-0000-7000-8000-000000000777"⟩⟩
  let ins ← match ← db.mergeOneReturning (M := DefItem) {
      id := fixedId
      token := .present "original-token"
      optToken := .present (some "original-opt")
      label := "v1"
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"initial merge failed: {e}"
  assertEq "initial merge action" ins.action .inserted
  assertEq "zero calls when supplied" (← genLogRef.get).size 0

  -- Merge existing row omitting `token` and `optToken`: UPDATE path must NOT overwrite with generated candidate!
  let upd ← match ← db.mergeOneReturning (M := DefItem) {
      id := fixedId
      label := "v2"
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"update merge failed: {e}"
  assertEq "second merge action" upd.action .updated
  assertEq "label updated" upd.value.label "v2"
  assertEq "token preserved (generated candidate discarded)" upd.value.token "original-token"
  assertEq "optToken preserved (generated candidate discarded)" upd.value.optToken (some "original-opt")

@[test db sqlite "SQLite transaction clock (`now`) is shared across statements and savepoints, resampled on new outer tx."]
public def testSqliteTransactionClock {b : Sql.Backend} (_db : Db b) : IO Unit := do
  let clockCounter ← IO.mkRef (1000 : Int)
  let deterministicClock : IO Std.Time.Timestamp := do
    let sec ← clockCounter.modifyGet fun s => (s, s + 60)
    return Std.Time.Timestamp.ofSecondsSinceUnixEpoch (Std.Time.Second.Offset.ofInt sec)

  SQLx.withPool "sqlite::memory:" (target := .sqlite) (config := { clock := deterministicClock }) fun db => do
    resetTables db [Sql.Table.schema (b := .sqlite) DefClockItem]
    -- Outer tx 1: two statements + nested savepoint all share t = 1000
    let (r1, r2, r3) ← db.withTx fun tx => do
      let ia : DefClockItem.Insert := { label := "a" }
      let a ← match ← tx.insertOneReturning (b := .sqlite) (M := DefClockItem) ia with
        | .ok v => pure v | .error e => throw <| IO.userError s!"insert a: {e}"
      let ib : DefClockItem.Insert := { label := "b" }
      let b ← match ← tx.insertOneReturning (b := .sqlite) (M := DefClockItem) ib with
        | .ok v => pure v | .error e => throw <| IO.userError s!"insert b: {e}"
      let c ← tx.withTx fun sp => do
        let ic : DefClockItem.Insert := { label := "c" }
        match ← sp.insertOneReturning (b := .sqlite) (M := DefClockItem) ic with
        | .ok v => pure v | .error e => throw <| IO.userError s!"insert c: {e}"
      pure (a, b, c)
    assertEq "r1 and r2 share outer tx clock" r1.createdAt r2.createdAt
    assertEq "nested savepoint r3 shares outer tx clock" r1.createdAt r3.createdAt
    assertEq "r1 createdAt == updatedAt" r1.createdAt.value r1.updatedAt.value

    -- Outer tx 2: clock is resampled (t = 1060)
    let r4 ← db.withTx fun tx => do
      let id_ : DefClockItem.Insert := { label := "d" }
      match ← tx.insertOneReturning (b := .sqlite) (M := DefClockItem) id_ with
      | .ok v => pure v | .error e => throw <| IO.userError s!"insert d: {e}"
    assertTrue "new outer tx resamples clock" (r4.createdAt != r1.createdAt)

@[test db postgres "Mixed batch invokes app generators only for omitted cells in input/field order, and plan reuse generates fresh values."]
public def testMixedBatchOrderAndPlanReusePg (db : Db .postgres) : IO Unit := runMixedBatchOrderAndPlanReuse db

@[test db sqlite "Mixed batch invokes app generators only for omitted cells in input/field order, and plan reuse generates fresh values."]
public def testMixedBatchOrderAndPlanReuseSq (db : Db .sqlite) : IO Unit := runMixedBatchOrderAndPlanReuse db

@[test db postgres "Failing app generator rolls back whole batch without writing and returns sanitized HTTP 500."]
public def testFailingGeneratorNoWriteAndSanitized500Pg (db : Db .postgres) : IO Unit := runFailingGeneratorNoWriteAndSanitized500 db

@[test db sqlite "Failing app generator rolls back whole batch without writing and returns sanitized HTTP 500."]
public def testFailingGeneratorNoWriteAndSanitized500Sq (db : Db .sqlite) : IO Unit := runFailingGeneratorNoWriteAndSanitized500 db

@[test db postgres "byBackend mixes SQL expression on PostgreSQL with app generator on SQLite without extra calls."]
public def testReceiptByBackendCallCountsPg (db : Db .postgres) : IO Unit := runReceiptByBackendCallCounts db

@[test db sqlite "byBackend mixes SQL expression on PostgreSQL with app generator on SQLite without extra calls."]
public def testReceiptByBackendCallCountsSq (db : Db .sqlite) : IO Unit := runReceiptByBackendCallCounts db

@[test db postgres "Unversioned merge evaluates app generators once per omitted row and discards them on conflict update."]
public def testUnversionedMergeDiscardsGeneratedOnUpdatePg (db : Db .postgres) : IO Unit := runUnversionedMergeDiscardsGeneratedOnUpdate db

@[test db sqlite "Unversioned merge evaluates app generators once per omitted row and discards them on conflict update."]
public def testUnversionedMergeDiscardsGeneratedOnUpdateSq (db : Db .sqlite) : IO Unit := runUnversionedMergeDiscardsGeneratedOnUpdate db

end

end AppFrameTests.Defaults
