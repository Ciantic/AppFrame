module

import AppFrame
import AppFrame.UserService
public import AppFrame.Db
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Mergeable.Db
import AppFrameTests.DbHarness
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Mergeable.SQLx

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Mergeable
open AppFrameTests.Harness

private structure MDbOrgId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MDbOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MDbNoteId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MDbOrg where
  id : MDbOrgId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbMergeable, BEq, Repr

@[db_write_guard (tenantId)]
private structure MDbOrder where
  id : MDbOrderId
  tenantId : AppFrame.UserService.TenantId
  orgId : Option MDbOrgId := none
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def mDbOrderOrgRel : AppFrame.Relations.Relation MDbOrder MDbOrg :=
  { name := "org"
    cardinality := .optionalOne
    joinColumns := [("orgId", "id")]
    foreignKey := some {} }

deriving instance DbTable, DbKeys, DbInsertable, DbMergeable for MDbOrder

@[db_write_guard (tenantId)]
private structure MDbTenantNote where
  id : MDbNoteId
  tenantId : AppFrame.UserService.TenantId
  body : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

@[db_primary_key (language, key)]
private structure MDbTranslation where
  language : String
  key : String
  value : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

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
    Sql.Table.schema (b := b) MDbOrg,
    Sql.Table.schema (b := b) MDbOrder,
    Sql.Table.schema (b := b) MDbTenantNote,
    Sql.Table.schema (b := b) MDbTranslation
  ]
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_m_db_orgs_name\" ON \"m_db_orgs\" (\"name\")"
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_m_db_orders_number\" ON \"m_db_orders\" (\"number\")"

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"99999999-9999-7999-8999-999999999999"⟩⟩

private def orderId1 : MDbOrderId :=
  ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩

private def orderId2 : MDbOrderId :=
  ⟨⟨"33333333-3333-7333-8333-333333333333"⟩⟩

private def orderId3 : MDbOrderId :=
  ⟨⟨"44444444-4444-7444-8444-444444444444"⟩⟩

private def missingOrderId : MDbOrderId :=
  ⟨⟨"aaaaaaaa-aaaa-7aaa-8aaa-aaaaaaaaaaaa"⟩⟩

private def missingOrgId : MDbOrgId :=
  ⟨⟨"bbbbbbbb-bbbb-7bbb-8bbb-bbbbbbbbbbbb"⟩⟩

private def noteId1 : MDbNoteId :=
  ⟨⟨"cccccccc-cccc-7ccc-8ccc-cccccccccccc"⟩⟩

private def runSingleMergeInsertAndUpdate (db : Db b) : IO Unit := do
  setupTables db
  let org ← match ← db.insertOneReturning (M := MDbOrg) { name := "Acme" } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed org failed: {e}"

  -- 1. Merge new row (version := none) -> inserted
  let ins ← match ← db.mergeOneReturning (M := MDbOrder) {
      id := orderId1
      tenantId := tenant1
      orgId := some org.id
      number := some "ORD-1"
      total := 100
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"mergeOneReturning insert failed: {e}"
  assertEq "first merge action" ins.action .inserted
  assertEq "inserted id" ins.value.id orderId1
  assertEq "inserted version" ins.value.version.value 0
  assertEq "inserted number" ins.value.number (some "ORD-1")
  assertEq "inserted total" ins.value.total 100

  -- 2. Merge existing row with matching version, omitting nullable `number` -> updated & number cleared
  let upd ← match ← db.mergeOneReturning (M := MDbOrder) {
      id := orderId1
      tenantId := tenant1
      orgId := some org.id
      number := none
      total := 250
      version := some ins.value.version
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"mergeOneReturning update failed: {e}"
  assertEq "second merge action" upd.action .updated
  assertEq "updated version" upd.value.version.value 1
  assertEq "updated total" upd.value.total 250
  assertEq "omitted nullable field cleared to none" upd.value.number none
  assertEq "createdAt preserved on update" upd.value.createdAt ins.value.createdAt

private def runMixedBatchMergeAndRollback (db : Db b) : IO Unit := do
  setupTables db
  let seeded ← match ← db.mergeOneReturning (M := MDbOrder) {
      id := orderId1
      tenantId := tenant1
      number := some "ORD-A"
      total := 10
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"seed order failed: {e}"

  -- Mixed batch: [insert orderId2, update orderId1, insert orderId3] with ragged text[] tags & mixed Present
  let batch : Array MDbOrder.Merge := #[
    { id := orderId2, tenantId := tenant1, number := some "ORD-B", total := 20,
      tags := ["alpha", "beta,gamma", "quote\"and\\slash", "{brace}", "NULL", ""] },
    { seeded.value.toMerge with total := 15, tags := ["only-one"], updatedAt := .absent },
    { id := orderId3, tenantId := tenant1, number := some "ORD-C", total := 30, tags := [] }
  ]
  let outcomes ← match ← db.mergeReturning (M := MDbOrder) batch with
    | .ok os => pure os
    | .error e => throw <| IO.userError s!"batch merge failed: {e}"
  assertEq "batch size" outcomes.size 3
  let [r0, r1, r2] := outcomes.toList
    | throw <| IO.userError s!"expected 3 outcomes, got {outcomes.size}"
  assertEq "r0 id" r0.value.id orderId2
  assertEq "r0 action" r0.action .inserted
  assertEq "r0 version" r0.value.version.value 0
  assertEq "r0 tags round-trip" r0.value.tags ["alpha", "beta,gamma", "quote\"and\\slash", "{brace}", "NULL", ""]
  assertEq "r1 id" r1.value.id orderId1
  assertEq "r1 action" r1.action .updated
  assertEq "r1 version" r1.value.version.value 1
  assertEq "r1 tags round-trip" r1.value.tags ["only-one"]
  assertEq "r2 id" r2.value.id orderId3
  assertEq "r2 action" r2.action .inserted
  assertEq "r2 version" r2.value.version.value 0
  assertEq "r2 tags round-trip" r2.value.tags []

  -- Existing row with version := none -> versionConflict & whole batch rolls back
  match ← db.merge (M := MDbOrder) #[
    { id := orderId2, tenantId := tenant1, version := some { value := 0 }, total := 999 },
    { id := orderId1, tenantId := tenant1, version := none, total := 888 }
  ] with
  | .error (.versionConflict _) => pure ()
  | .error e => throw <| IO.userError s!"expected versionConflict for existing row with version=none, got {e}"
  | .ok _ => throw <| IO.userError "expected versionConflict, got ok"

  -- Existing row with stale version -> versionConflict & whole batch rolls back
  match ← db.merge (M := MDbOrder) #[
    { id := orderId2, tenantId := tenant1, version := some { value := 0 }, total := 999 },
    { id := orderId1, tenantId := tenant1, version := some { value := 0 }, total := 888 }
  ] with
  | .error (.versionConflict _) => pure ()
  | .error e => throw <| IO.userError s!"expected versionConflict for stale version, got {e}"
  | .ok _ => throw <| IO.userError "expected versionConflict, got ok"

  -- Missing row with version := some 0 -> notFound (does NOT silently resurrect)
  match ← db.merge (M := MDbOrder) #[
    { id := orderId2, tenantId := tenant1, version := some { value := 0 }, total := 999 },
    { id := missingOrderId, tenantId := tenant1, version := some { value := 0 }, total := 55 }
  ] with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for missing row with version=some, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound, got ok"

  -- Multi-row missing-key diagnostic (2 missing rows -> notFound via UNNEST diagnostic SELECT)
  let missingOrderId2 : MDbOrderId := ⟨⟨"dddddddd-dddd-7ddd-8ddd-dddddddddddd"⟩⟩
  match ← db.merge (M := MDbOrder) #[
    { id := missingOrderId, tenantId := tenant1, version := some { value := 0 }, total := 55 },
    { id := missingOrderId2, tenantId := tenant1, version := some { value := 0 }, total := 66 }
  ] with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for multi-row missing batch, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound for multi-row missing batch, got ok"

  -- Verify orderId2 was NOT modified by any rolled-back batch
  let oidParam ← IO.ofExcept <| Sql.SqlColumn.encode (b := b) orderId2
  let rows ← db.query "SELECT \"total\", \"version\" FROM \"m_db_orders\" WHERE \"id\" = $1" #[oidParam]
  assertEq "orderId2 still exists" rows.size 1
  AppFrameTests.DbHarness.expectCol b "orderId2 total rolled back" rows[0]! "total" (20 : Int64)
  AppFrameTests.DbHarness.expectCol b "orderId2 version rolled back" rows[0]! "version" (0 : Int64)

private def runCrossTenantIsolation (db : Db b) : IO Unit := do
  setupTables db
  -- Versioned model
  let seeded ← match ← db.mergeOneReturning (M := MDbOrder) {
      id := orderId1
      tenantId := tenant1
      total := 50
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"seed order failed: {e}"

  -- Tenant 2 attempts to overwrite Tenant 1's row (with version=some 0 AND with version=none)
  for ver in [some seeded.value.version, none] do
    match ← db.mergeOne (M := MDbOrder) {
      id := orderId1
      tenantId := tenant2
      version := ver
      total := 999
    } with
    | .error (.notFound _) => pure ()
    | .error e => throw <| IO.userError s!"expected notFound on cross-tenant versioned merge, got {e}"
    | .ok _ => throw <| IO.userError "expected notFound on cross-tenant versioned merge, got ok"

  -- Unversioned tenant-owned model
  let _ ← match ← db.mergeOne (M := MDbTenantNote) {
      id := noteId1
      tenantId := tenant1
      body := "tenant1 secret"
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"seed note failed: {e}"

  match ← db.mergeOne (M := MDbTenantNote) {
    id := noteId1
    tenantId := tenant2
    body := "hijacked"
  } with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound on cross-tenant unversioned merge, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound on cross-tenant unversioned merge, got ok"

  -- Verify Tenant 1's note is untouched
  let nidParam ← IO.ofExcept <| Sql.SqlColumn.encode (b := b) noteId1
  let rows ← db.query "SELECT \"body\" FROM \"m_db_tenant_notes\" WHERE \"id\" = $1" #[nidParam]
  assertEq "note exists" rows.size 1
  AppFrameTests.DbHarness.expectCol b "note body untouched" rows[0]! "body" "tenant1 secret"

private def runUnversionedCompositePkAndConstraints (db : Db b) : IO Unit := do
  setupTables db
  let r1 ← match ← db.merge (M := MDbTranslation) #[
      { language := "en", key := "hello", value := "Hello" },
      { language := "fi", key := "hello", value := "Hei" }
    ] with
    | .ok os => pure os
    | .error e => throw <| IO.userError s!"first translation merge failed: {e}"
  assertEq "first merge actions" (r1.map (·.action)) #[.inserted, .inserted]

  let r2 ← match ← db.mergeReturning (M := MDbTranslation) #[
      { language := "en", key := "hello", value := "Hello!" },
      { language := "sv", key := "hello", value := "Hej" }
    ] with
    | .ok os => pure os
    | .error e => throw <| IO.userError s!"second translation merge failed: {e}"
  let [t0, t1] := r2.toList
    | throw <| IO.userError s!"expected 2 outcomes, got {r2.size}"
  assertEq "second merge actions" (r2.map (·.action)) #[.updated, .inserted]
  assertEq "updated en value" t0.value.value "Hello!"
  assertEq "inserted sv value" t1.value.value "Hej"

  -- Unique constraint violation (23505) -> conflict
  let _ ← match ← db.mergeOne (M := MDbOrder) {
      id := orderId1, tenantId := tenant1, number := some "DUP-1", total := 1
    } with
    | .ok o => pure o
    | .error e => throw <| IO.userError s!"seed DUP-1 failed: {e}"
  match ← db.mergeOne (M := MDbOrder) {
    id := orderId2, tenantId := tenant1, number := some "DUP-1", total := 2
  } with
  | .error (.conflict _) => pure ()
  | .error e => throw <| IO.userError s!"expected conflict on unique violation, got {e}"
  | .ok _ => throw <| IO.userError "expected conflict on unique violation, got ok"

  -- Foreign key violation (23503) -> foreignKeyViolation
  match ← db.mergeOne (M := MDbOrder) {
    id := orderId3, tenantId := tenant1, orgId := some missingOrgId, total := 3
  } with
  | .error (.foreignKeyViolation _) => pure ()
  | .error e => throw <| IO.userError s!"expected foreignKeyViolation, got {e}"
  | .ok _ => throw <| IO.userError "expected foreignKeyViolation, got ok"

@[test db postgres "Single merge insert and update."]
public def testSingleMergeInsertAndUpdatePg (db : Db .postgres) : IO Unit := runSingleMergeInsertAndUpdate db

@[test db sqlite "Single merge insert and update."]
public def testSingleMergeInsertAndUpdateSq (db : Db .sqlite) : IO Unit := runSingleMergeInsertAndUpdate db

@[test db postgres "Mixed batch merge and rollback."]
public def testMixedBatchMergeAndRollbackPg (db : Db .postgres) : IO Unit := runMixedBatchMergeAndRollback db

@[test db sqlite "Mixed batch merge and rollback."]
public def testMixedBatchMergeAndRollbackSq (db : Db .sqlite) : IO Unit := runMixedBatchMergeAndRollback db

@[test db postgres "Merge cross-tenant isolation."]
public def testCrossTenantIsolationPg (db : Db .postgres) : IO Unit := runCrossTenantIsolation db

@[test db sqlite "Merge cross-tenant isolation."]
public def testCrossTenantIsolationSq (db : Db .sqlite) : IO Unit := runCrossTenantIsolation db

@[test db postgres "Merge unversioned composite PK and constraints."]
public def testUnversionedCompositePkAndConstraintsPg (db : Db .postgres) : IO Unit := runUnversionedCompositePkAndConstraints db

@[test db sqlite "Merge unversioned composite PK and constraints."]
public def testUnversionedCompositePkAndConstraintsSq (db : Db .sqlite) : IO Unit := runUnversionedCompositePkAndConstraints db

end

end AppFrameTests.Repository.Mergeable.SQLx
