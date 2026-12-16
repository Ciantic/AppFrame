module

import AppFrame
import AppFrame.UserService
public import AppFrame.SQLx.Core
import AppFrame.Repository.Insertable.SQLx
import AppFrame.Repository.Patchable.SQLx
import AppFrameTests.DbHarness
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Patchable.SQLx

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.SQLx
open AppFrame.Postgres (toSqlValue)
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
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

@[db_primary_key (language, key)]
private structure PDbTranslation where
  language : String
  key : String
  value : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

private def setupTables (db : Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"p_db_translations\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"p_db_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"p_db_orgs\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"p_db_orgs\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"name\" text NOT NULL UNIQUE)"
  discard <| db.execute
    "CREATE TABLE \"p_db_orders\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"orgId\" uuid NULL REFERENCES \"p_db_orgs\"(\"id\"),
      \"number\" text NULL,
      \"total\" int8 NOT NULL DEFAULT 0,
      \"tags\" text[] NOT NULL DEFAULT '{}',
      \"createdAt\" timestamptz NOT NULL DEFAULT now(),
      \"updatedAt\" timestamptz NOT NULL DEFAULT now(),
      \"deletedAt\" timestamptz NULL,
      \"version\" int8 NOT NULL DEFAULT 0
    )"
  discard <| db.execute
    "CREATE TABLE \"p_db_translations\" (
      \"language\" text NOT NULL,
      \"key\" text NOT NULL,
      \"value\" text NOT NULL,
      PRIMARY KEY (\"language\", \"key\")
    )"

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"99999999-9999-7999-8999-999999999999"⟩⟩

private def missingOrderId : PDbOrderId :=
  ⟨⟨"aaaaaaaa-aaaa-7aaa-8aaa-aaaaaaaaaaaa"⟩⟩

@[test db "Single-row patch updates only present fields, increments version, and returns PKV."]
public def testSinglePatchAndVersionBump (db : Db) : IO Unit := do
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

@[test db "Batch patch handles heterogeneous columns, preserves input order, and rolls back on version conflict."]
public def testBatchPatchHeterogeneousAndRollback (db : Db) : IO Unit := do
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
  let rows ← db.query "SELECT \"total\", \"version\" FROM \"p_db_orders\" WHERE \"id\" = $1" #[toSqlValue o0.id]
  assertEq "o0 still exists" rows.size 1
  AppFrameTests.DbHarness.expectCol "o0 total rolled back" rows[0]! "total" (10 : Int64)
  AppFrameTests.DbHarness.expectCol "o0 version rolled back" rows[0]! "version" (1 : Int64)

@[test db "Patch diagnoses notFound for missing row or mismatched tenantId, and handles unversioned composite PK."]
public def testNotFoundCrossTenantAndUnversioned (db : Db) : IO Unit := do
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

@[test db "Unique and FK violations during patch roll back nested savepoints cleanly."]
public def testConstraintErrorsAndSavepoints (db : Db) : IO Unit := do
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
    let rows ← tx.query "SELECT \"total\" FROM \"p_db_orders\" WHERE \"id\" = $1" #[toSqlValue order.id]
    AppFrameTests.DbHarness.expectCol "outer tx survived savepoint rollbacks" rows[0]! "total" (55 : Int64)

end AppFrameTests.Repository.Patchable.SQLx
