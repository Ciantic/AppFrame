module

import AppFrame
import AppFrame.UserService
public import AppFrame.Db
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import AppFrameTests.DbHarness
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Patchable.SQLx

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrameTests.Harness

private structure PDbOrgId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PDbOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PDbOrg where
  id : PDbOrgId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

@[db_write_guard (tenantId)]
private structure PDbOrder where
  id : PDbOrderId
  tenantId : AppFrame.UserService.TenantId
  orgId : Option PDbOrgId := none
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def pDbOrderOrgRel : AppFrame.Relations.Relation PDbOrder PDbOrg :=
  { name := "org"
    cardinality := .optionalOne
    joinColumns := [("orgId", "id")]
    foreignKey := some {} }

deriving instance DbTable, DbKeys, DbInsertable, DbPatchable for PDbOrder

@[db_primary_key (language, key)]
private structure PDbTranslation where
  language : String
  key : String
  value : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

section
variable {b : Sql.Backend}
  [Sql.SqlColumn b Primitives.UuidV7]
  [Sql.SqlColumn b String]
  [Sql.SqlColumn b Int64]
  [Sql.SqlColumn b Bool]
  [Sql.SqlColumn b Std.Time.Timestamp]
  [Sql.SqlColumn b (List String)]
  [Sql.SqlColumn b Primitives.LanguageCode]

private def setupTables (db : Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := b) PDbOrg,
    Sql.Table.schema (b := b) PDbOrder,
    Sql.Table.schema (b := b) PDbTranslation
  ]
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_p_db_orgs_name\" ON \"p_db_orgs\" (\"name\")"

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"99999999-9999-7999-8999-999999999999"⟩⟩

private def missingOrderId : PDbOrderId :=
  ⟨⟨"aaaaaaaa-aaaa-7aaa-8aaa-aaaaaaaaaaaa"⟩⟩

private def runSinglePatchAndVersionBump (db : Db b) : IO Unit := do
  setupTables db
  let org ← match ← db.insertOneReturning (M := PDbOrg) { name := "Acme" } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed org failed: {e}"
  let order ← match ← db.insertOneReturning (M := PDbOrder) {
      tenantId := tenant1
      orgId := some org.id
      number := some "ORD-1"
      total := 100
    } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed order failed: {e}"
  assertEq "initial version" order.version.value 0

  let p1 : PDbOrder.Patch := {
    order.emptyPatch with
    total := .present 250
  }
  let res1 ← match ← db.patchOne (M := PDbOrder) p1 with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"patchOne failed: {e}"
  assertEq "returned id" res1.id order.id
  assertEq "returned incremented version" res1.version.value 1

  -- Chain second patch using returned version, clearing nullable `number` to NULL
  let p2 : PDbOrder.Patch := {
    id := res1.id
    tenantId := some tenant1
    version := res1.version
    number := .present none
  }
  let updated ← match ← db.patchOneReturning (M := PDbOrder) p2 with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"patchOneReturning failed: {e}"
  assertEq "version incremented to 2" updated.version.value 2
  assertEq "total preserved from first patch" updated.total 250
  assertEq "number cleared to none" updated.number none
  assertEq "orgId preserved" updated.orgId (some org.id)

private def runBatchPatchHeterogeneousAndRollback (db : Db b) : IO Unit := do
  setupTables db
  let inserted ← match ← db.insertReturning (M := PDbOrder) #[
      { tenantId := tenant1, number := some "A", total := 10 },
      { tenantId := tenant1, number := some "B", total := 20 },
      { tenantId := tenant1, number := some "C", total := 30 }
    ] with
    | .ok rows => pure rows
    | .error e => throw <| IO.userError s!"seed batch failed: {e}"

  let [o0, o1, o2] := inserted.toList
    | throw <| IO.userError s!"expected 3 inserted rows, got {inserted.size}"

  -- Heterogeneous batch in reverse order: verify output order matches input order, including mixed text[] tags
  let batch : Array PDbOrder.Patch := #[
    { o2.emptyPatch with total := .present 300, tags := .present ["alpha", "beta,gamma", "quote\"and\\slash"] },
    { o0.emptyPatch with number := .present none },
    { o1.emptyPatch with number := .present (some "B-2"), total := .present 200, tags := .present [] }
  ]
  let patched ← match ← db.patchReturning (M := PDbOrder) batch with
    | .ok rows => pure rows
    | .error e => throw <| IO.userError s!"batch patchReturning failed: {e}"
  assertEq "batch result size" patched.size 3
  let [p0, p1, p2] := patched.toList
    | throw <| IO.userError s!"expected 3 patched rows, got {patched.size}"
  assertEq "order[0] matches input[0]" p0.id o2.id
  assertEq "order[1] matches input[1]" p1.id o0.id
  assertEq "order[2] matches input[2]" p2.id o1.id
  assertEq "o2 total updated" p0.total 300
  assertEq "o2 number preserved" p0.number (some "C")
  assertEq "o2 tags updated" p0.tags ["alpha", "beta,gamma", "quote\"and\\slash"]
  assertEq "o0 number cleared" p1.number none
  assertEq "o0 total preserved" p1.total 10
  assertEq "o0 tags preserved" p1.tags []
  assertEq "o1 number updated" p2.number (some "B-2")
  assertEq "o1 total updated" p2.total 200
  assertEq "o1 tags updated to empty" p2.tags []
  assertEq "all versions incremented to 1" (patched.map (·.version.value)) #[1, 1, 1]

  -- Now attempt a batch where one row has stale version (0 instead of 1): whole batch must roll back
  let staleBatch : Array PDbOrder.Patch := #[
    { id := o0.id, tenantId := some tenant1, version := { value := 1 }, total := .present 999 },
    { id := o1.id, tenantId := some tenant1, version := { value := 0 }, total := .present 888 }
  ]
  match ← db.patch (M := PDbOrder) staleBatch with
  | .error (.versionConflict _) => pure ()
  | .error e => throw <| IO.userError s!"expected versionConflict, got {e}"
  | .ok _ => throw <| IO.userError "expected versionConflict, got ok"

  -- Verify o0 was NOT modified (total still 10, version still 1)
  let oidParam ← IO.ofExcept <| Sql.SqlColumn.encode (b := b) o0.id
  let rows ← db.query "SELECT \"total\", \"version\" FROM \"p_db_orders\" WHERE \"id\" = $1" #[oidParam]
  assertEq "o0 still exists" rows.size 1
  AppFrameTests.DbHarness.expectCol b "o0 total rolled back" rows[0]! "total" (10 : Int64)
  AppFrameTests.DbHarness.expectCol b "o0 version rolled back" rows[0]! "version" (1 : Int64)

private def runNotFoundCrossTenantAndUnversioned (db : Db b) : IO Unit := do
  setupTables db
  let o ← match ← db.insertOneReturning (M := PDbOrder) { tenantId := tenant1, total := 10 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed order failed: {e}"

  -- Missing row -> notFound
  match ← db.patchOne (M := PDbOrder) {
      id := missingOrderId, tenantId := some tenant1, version := { value := 0 }, total := .present 5
    } with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for missing row, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound for missing row, got ok"

  -- Existing row id with wrong tenantId -> notFound (must not mutate or report versionConflict)
  match ← db.patchOne (M := PDbOrder) {
      id := o.id, tenantId := some tenant2, version := { value := 0 }, total := .present 5
    } with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for wrong tenantId, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound for wrong tenantId, got ok"

  -- Unversioned composite PK model
  discard <| db.insert (M := PDbTranslation) #[
    { language := "en", key := "hi", value := "Hello" },
    { language := "fi", key := "hi", value := "Hei" }
  ]
  let tRes ← match ← db.patch (M := PDbTranslation) #[
      { language := "fi", key := "hi", value := .present "Moi" },
      { language := "en", key := "hi", value := .present "Hi!" }
    ] with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"translation patch failed: {e}"
  let [t0, t1] := tRes.toList
    | throw <| IO.userError s!"expected 2 translation results, got {tRes.size}"
  assertEq "translation[0] language" t0.language "fi"
  assertEq "translation[1] language" t1.language "en"

private def runConstraintErrorsAndSavepoints (db : Db b) : IO Unit := do
  setupTables db
  let _org1 ← match ← db.insertOneReturning (M := PDbOrg) { name := "Alpha" } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed org1 failed: {e}"
  let org2 ← match ← db.insertOneReturning (M := PDbOrg) { name := "Beta" } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed org2 failed: {e}"
  let order ← match ← db.insertOneReturning (M := PDbOrder) { tenantId := tenant1, total := 10 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed order failed: {e}"

  db.withTx fun tx => do
    -- Valid patch inside outer tx
    match ← tx.patchOne (M := PDbOrder) { order.emptyPatch with total := .present 55 } with
    | .ok _ => pure ()
    | .error e => throw <| IO.userError s!"tx patch failed: {e}"

    -- Unique violation on org2 name -> conflict inside nested savepoint
    match ← tx.patchOne (M := PDbOrg) { id := org2.id, name := .present "Alpha" } with
    | .error (.conflict _) => pure ()
    | .error e => throw <| IO.userError s!"expected conflict, got {e}"
    | .ok _ => throw <| IO.userError "expected conflict, got ok"

    -- FK violation on order.orgId -> foreignKeyViolation inside nested savepoint
    let bogusOrgId : PDbOrgId := ⟨⟨"bbbbbbbb-bbbb-7bbb-8bbb-bbbbbbbbbbbb"⟩⟩
    match ← tx.patchOne (M := PDbOrder) {
        id := order.id, tenantId := some tenant1, version := { value := 1 }, orgId := .present (some bogusOrgId)
      } with
    | .error (.foreignKeyViolation _) => pure ()
    | .error e => throw <| IO.userError s!"expected foreignKeyViolation, got {e}"
    | .ok _ => throw <| IO.userError "expected foreignKeyViolation, got ok"

    -- Outer tx survived and sees total = 55
    let oidParam ← IO.ofExcept <| Sql.SqlColumn.encode (b := b) order.id
    let rows ← tx.query "SELECT \"total\" FROM \"p_db_orders\" WHERE \"id\" = $1" #[oidParam]
    AppFrameTests.DbHarness.expectCol b "outer tx survived savepoint rollbacks" rows[0]! "total" (55 : Int64)

@[test db postgres "Single patch and version bump."]
public def testSinglePatchAndVersionBumpPg (db : Db .postgres) : IO Unit := runSinglePatchAndVersionBump db

@[test db sqlite "Single patch and version bump."]
public def testSinglePatchAndVersionBumpSq (db : Db .sqlite) : IO Unit := runSinglePatchAndVersionBump db

@[test db postgres "Batch patch heterogeneous and rollback."]
public def testBatchPatchHeterogeneousAndRollbackPg (db : Db .postgres) : IO Unit := runBatchPatchHeterogeneousAndRollback db

@[test db sqlite "Batch patch heterogeneous and rollback."]
public def testBatchPatchHeterogeneousAndRollbackSq (db : Db .sqlite) : IO Unit := runBatchPatchHeterogeneousAndRollback db

@[test db postgres "Patch notFound, cross-tenant, and unversioned."]
public def testNotFoundCrossTenantAndUnversionedPg (db : Db .postgres) : IO Unit := runNotFoundCrossTenantAndUnversioned db

@[test db sqlite "Patch notFound, cross-tenant, and unversioned."]
public def testNotFoundCrossTenantAndUnversionedSq (db : Db .sqlite) : IO Unit := runNotFoundCrossTenantAndUnversioned db

@[test db postgres "Patch constraint errors and savepoints."]
public def testConstraintErrorsAndSavepointsPg (db : Db .postgres) : IO Unit := runConstraintErrorsAndSavepoints db

@[test db sqlite "Patch constraint errors and savepoints."]
public def testConstraintErrorsAndSavepointsSq (db : Db .sqlite) : IO Unit := runConstraintErrorsAndSavepoints db

end

end AppFrameTests.Repository.Patchable.SQLx
