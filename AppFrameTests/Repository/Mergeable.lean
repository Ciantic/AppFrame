module

import AppFrame
import AppFrame.Postgres
import AppFrame.Planning
import AppFrame.SDK.Zod
import AppFrame.UserService
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Mergeable

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Mergeable
open AppFrameTests.Harness

private structure MOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure MOrder where
  id : MOrderId
  tenantId : AppFrame.UserService.TenantId
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

@[db_write_guard (tenantId)]
private structure MMembership where
  userId : MUserId
  tenantId : AppFrame.UserService.TenantId
  role : String := "member"
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

private structure MGlobalItem where
  id : MGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

@[db_primary_key (language, key)]
private structure MTranslation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def orderId1 : MOrderId :=
  ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩

private def orderId2 : MOrderId :=
  ⟨⟨"33333333-3333-7333-8333-333333333333"⟩⟩

private def userId1 : MUserId :=
  ⟨⟨"44444444-4444-7444-8444-444444444444"⟩⟩

private def globalId1 : MGlobalItemId :=
  ⟨⟨"55555555-5555-7555-8555-555555555555"⟩⟩

@[test "Derived M.Merge keeps PK/tenant required, makes version optional, and supports M.toMerge."]
public def testMergeDerivingAndJson : IO Unit := do
  let m : MOrder.Merge := {
    id := orderId1
    tenantId := tenant1
    total := 42
  }
  assertTrue "version defaults to none" (m.version == none)
  assertTrue "number defaults to none" (m.number == none)
  assertTrue "tags defaults to []" (m.tags == [])
  assertTrue "createdAt defaults to absent" (m.createdAt == .absent)
  assertTrue "updatedAt defaults to absent" (m.updatedAt == .absent)
  assertTrue "deletedAt defaults to {}" (m.deletedAt == {})
  assertTrue "extractWriteGuardJson? present"
    (Mergeable.extractWriteGuardJson? (b := .postgres) (M := MOrder) m "tenantId" == some (Lean.toJson tenant1))

  let ts ← Std.Time.Timestamp.now
  let fullOrder : MOrder := {
    id := orderId1
    tenantId := tenant1
    number := some "ORD-1"
    total := 100
    tags := ["a"]
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
    deletedAt := {}
    version := { value := 3 }
  }
  let asMerge := fullOrder.toMerge
  assertTrue "toMerge copies id" (asMerge.id == orderId1)
  assertTrue "toMerge copies tenantId" (asMerge.tenantId == tenant1)
  assertTrue "toMerge wraps version in some" (asMerge.version == some { value := 3 })
  assertTrue "toMerge wraps createdAt in present" (asMerge.createdAt == .present ⟨ts⟩)
  assertTrue "toMerge wraps updatedAt in present" (asMerge.updatedAt == .present ⟨ts⟩)
  assertTrue "toMerge copies total" (asMerge.total == 100)

  -- JSON round-trip without version
  let jsonStr := Lean.toJson m |>.compress
  assertTrue "omits absent version from JSON" (!(jsonStr.contains "version"))
  assertTrue "omits absent createdAt from JSON" (!(jsonStr.contains "createdAt"))
  let decoded ← match (Lean.fromJson? (Lean.toJson m) : Except String MOrder.Merge) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"round-trip decode failed: {e}"
  assertTrue "round-trip equality" (decoded == m)

  -- JSON round-trip with explicit version
  let mWithVer : MOrder.Merge := { m with version := some { value := 5 }, number := some "INV-5" }
  let decodedWithVer ← match (Lean.fromJson? (Lean.toJson mWithVer) : Except String MOrder.Merge) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"round-trip with version failed: {e}"
  assertTrue "round-trip with version equality" (decodedWithVer == mWithVer)

  -- Explicit null for version, nullable fields, and DB-defaulted fields is accepted
  let nullOptJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("version", .null),
    ("number", .null),
    ("createdAt", .null),
    ("updatedAt", .null),
    ("deletedAt", .null)
  ]
  let decodedNulls ← match (Lean.fromJson? nullOptJson : Except String MOrder.Merge) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"null opt decode failed: {e}"
  assertTrue "version = null -> none" (decodedNulls.version == none)
  assertTrue "number = null -> none" (decodedNulls.number == none)
  assertTrue "createdAt = null -> absent" (decodedNulls.createdAt == .absent)
  assertTrue "updatedAt = null -> absent" (decodedNulls.updatedAt == .absent)
  assertTrue "total defaulted to 0" (decodedNulls.total == 0)

  -- Non-nullable defaulted field rejects explicit null
  let badTotalJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("total", .null)
  ]
  match (Lean.fromJson? badTotalJson : Except String MOrder.Merge) with
  | .ok _ => throw <| IO.userError "expected null on non-nullable field 'total' to be rejected"
  | .error _ => pure ()

  -- Missing required PK is rejected
  let missingIdJson := Lean.Json.mkObj [
    ("tenantId", Lean.toJson tenant1)
  ]
  match (Lean.fromJson? missingIdJson : Except String MOrder.Merge) with
  | .ok _ => throw <| IO.userError "expected missing required 'id' to be rejected"
  | .error _ => pure ()

@[test "Mergeable validation validates version and required fields."]
public def testMergeValidation : IO Unit := do
  let okMerge : MOrder.Merge := {
    id := orderId1
    tenantId := tenant1
    version := none
    total := 10
  }
  match AppFrame.Validation.validate okMerge with
  | .ok _ => pure ()
  | .errors e => throw <| IO.userError s!"expected valid merge, got {repr e}"

  let badVer : MOrder.Merge := {
    id := orderId1
    tenantId := tenant1
    version := some { value := -1 }
    total := 10
  }
  match AppFrame.Validation.validate badVer with
  | .ok _ => throw <| IO.userError "expected negative version to fail validation"
  | .errors _ => pure ()

@[test "Merge schema and Zod output match required/optional/nullable rules."]
public def testMergeSchemaAndZod : IO Unit := do
  let zod := AppFrame.SDK.Zod.render (AppFrame.Schema.Schema.schema MOrder.Merge)
  assertTrue "id is required" (!(zod.contains "id: z.exactOptional"))
  assertTrue "tenantId is required" (!(zod.contains "tenantId: z.exactOptional"))
  assertTrue "version is exactOptional nullable" (zod.contains "version: z.exactOptional(" && zod.contains ".nullable())")
  assertTrue "total is exactOptional non-nullable" (zod.contains "total: z.exactOptional(z.number().int())")
  assertTrue "number is exactOptional nullable" (zod.contains "number: z.exactOptional(z.string().nullable())")

  let outcomeZod := AppFrame.SDK.Zod.render (AppFrame.Schema.Schema.schema (MergeOutcome MOrder.PKV))
  assertTrue "outcome has action" (outcomeZod.contains "action:")
  assertTrue "outcome has value" (outcomeZod.contains "value:")

@[test "Merge preconditions reject empty batch, oversized batch, and duplicate keys."]
public def testMergePreconditions : IO Unit := do
  match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[] with
  | .error .emptyBatch => pure ()
  | other => throw <| IO.userError s!"expected emptyBatch, got {repr (other.map (·.sql))}"

  let m1 : MOrder.Merge := { id := orderId1, tenantId := tenant1, total := 1 }
  let m2 : MOrder.Merge := { id := orderId2, tenantId := tenant1, total := 2 }
  match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[m1, m2] (limits := { maxBatchSize := 1 }) with
  | .error (.batchTooLarge 2 1) => pure ()
  | other => throw <| IO.userError s!"expected batchTooLarge, got {repr (other.map (·.sql))}"

  match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[m1, m1] with
  | .error (.duplicateKey _) => pure ()
  | other => throw <| IO.userError s!"expected duplicateKey, got {repr (other.map (·.sql))}"

@[test "Merge SQL renders UNNEST column-array MERGE, composite PK MERGE, array casts, and mixed presence."]
public def testMergeSqlRendering : IO Unit := do
  let m1 : MOrder.Merge := { id := orderId1, tenantId := tenant1, total := 10, tags := ["a", "b,c"] }
  let m2 : MOrder.Merge := { id := orderId2, tenantId := tenant1, version := some { value := 2 }, total := 20, tags := [] }
  let plan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[m1, m2] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planMerge failed: {e}"
  let sql := plan.sql
  assertTrue "starts with MERGE INTO" (sql.startsWith "MERGE INTO \"m_orders\" AS _t")
  assertTrue "uses USING unnest(...)" (sql.contains "USING unnest($1::uuid[], $2::uuid[], $3::int8[],")
  assertTrue "joins on PK only" (sql.contains "ON _t.\"id\" = _v.\"k_0\" WHEN MATCHED")
  assertTrue "guards WHEN MATCHED with tenantId" (sql.contains "_t.\"tenantId\" = _v.\"wg_0\"")
  assertTrue "guards WHEN MATCHED with version" (sql.contains "_v.\"ver\" IS NOT NULL AND _t.\"version\" = _v.\"ver\"")
  assertTrue "guards WHEN NOT MATCHED with ver IS NULL" (sql.contains "WHEN NOT MATCHED AND _v.\"ver\" IS NULL THEN INSERT")
  assertTrue "increments version on update" (sql.contains "\"version\" = _t.\"version\" + 1")
  assertTrue "casts array column from text" (sql.contains "\"tags\" = _v.\"v_2\"::text[]")
  assertTrue "auto-bumps updatedAt when all absent" (sql.contains "\"updatedAt\" = now()")
  assertTrue "does not overwrite createdAt on update" (!(sql.contains "\"createdAt\" = "))
  assertTrue "returns merge_action()" (sql.contains "RETURNING merge_action() AS \"_mergeAction\"")
  assertEq "column-array param count (k_0, tenant, ver, number, total, tags, deletedAt)" plan.params.size 7
  assertEq "ver param binds int8 array with null and 2"
    plan.params[2]? (some (AppFrame.Sql.SqlValue.array #[.null, .int64 2] (some "int8")))
  assertEq "tags param binds text array of PG array literals"
    plan.params[5]? (some (AppFrame.Sql.SqlValue.array #[.text "{\"a\",\"b,c\"}", .text "{}"] (some "text")))

  -- Single-row and multi-row batches with same column presence produce identical SQL and param count
  let singlePlan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[m1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"single planMerge failed: {e}"
  assertEq "SQL is invariant to batch size" singlePlan.sql plan.sql
  assertEq "param count is invariant to batch size" singlePlan.params.size plan.params.size

  -- Multi-row diagnostic SELECT uses unnest
  match plan.plan.diagnostics? with
  | some factory =>
    let diags ← IO.ofExcept <| (factory #[0, 1]).mapError (IO.userError ∘ toString)
    let some diag := diags[0]? | throw <| IO.userError "expected diagnostic statement"
    assertTrue "multi-row diagnostic uses unnest"
      (diag.sql.contains "JOIN unnest($1::uuid[], $2::uuid[]) AS _v(\"k_0\", \"k_1\")")
    assertEq "multi-row diagnostic binds 2 column arrays" diag.binds.size 2
  | none => throw <| IO.userError "expected diagnostic SQL for versioned model"

  -- Composite PK with owner tenant inside PK (no separate tenant column)
  let mem : MMembership.Merge := { userId := userId1, tenantId := tenant1, role := "admin" }
  let memPlan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MMembership) #[mem] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planMerge membership failed: {e}"
  assertTrue "composite PK joins both columns"
    (memPlan.sql.contains "ON _t.\"userId\" = _v.\"k_0\" AND _t.\"tenantId\" = _v.\"k_1\"")
  assertTrue "no separate tenant alias when tenant is in PK" (!(memPlan.sql.contains "\"tenant\""))

  -- Unversioned global model
  let g : MGlobalItem.Merge := { id := globalId1, code := "X" }
  let gPlan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MGlobalItem) #[g] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planMerge global failed: {e}"
  assertTrue "unversioned global has unguarded WHEN MATCHED"
    (gPlan.sql.contains "WHEN MATCHED THEN UPDATE SET")
  assertTrue "unversioned global has unguarded WHEN NOT MATCHED"
    (gPlan.sql.contains "WHEN NOT MATCHED THEN INSERT")

  -- Mixed createdAt/updatedAt presence emits boolean mask arrays and CASE WHEN
  let ts ← Std.Time.Timestamp.now
  let mMixed : MOrder.Merge := { m1 with createdAt := .present ⟨ts⟩, updatedAt := .present ⟨ts⟩ }
  let mixedPlan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MOrder) #[mMixed, m2] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planMerge mixed failed: {e}"
  assertTrue "mixed presence binds boolean mask arrays"
    (mixedPlan.sql.contains "::boolean[]")
  assertTrue "mixed presence emits CASE WHEN for updatedAt"
    (mixedPlan.sql.contains "\"updatedAt\" = CASE WHEN _v.\"m_")
  assertTrue "mixed createdAt still not updated in UPDATE SET"
    (!(mixedPlan.sql.contains "\"createdAt\" = "))

  -- Composite custom PK model (Translation)
  let tr : MTranslation.Merge := { language := ⟨"en"⟩, key := "hello", value := "Hello" }
  let trPlan ← match AppFrame.Planning.planMerge (target := .postgres) (M := MTranslation) #[tr] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planMerge translation failed: {e}"
  assertTrue "translation joins on language and key"
    (trPlan.sql.contains "ON _t.\"language\" = _v.\"k_0\" AND _t.\"key\" = _v.\"k_1\"")

@[test "SqlValue.toPgArrayLiteral escapes special characters and distinguishes NULL from \"NULL\"."]
public def testPgArrayLiteralEncoding : IO Unit := do
  assertEq "empty array" (AppFrame.Postgres.toPgArrayLiteral #[]) "{}"
  assertEq "text with specials and NULL"
    (AppFrame.Postgres.toPgArrayLiteral #[.text "a,b", .text "x\"y\\z", .text "NULL", .text "", .null])
    "{\"a,b\",\"x\\\"y\\\\z\",\"NULL\",\"\",NULL}"
  assertEq "scalar ints and bools"
    (AppFrame.Postgres.toPgArrayLiteral #[.int64 1, .int64 (-2), .bool true, .null])
    "{1,-2,true,NULL}"

end AppFrameTests.Repository.Mergeable
