module

import AppFrame.Postgres

import AppFrame
import AppFrame.Postgres
import AppFrame.Planning
import AppFrame.SDK.Zod
import AppFrame.UserService
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Patchable

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Patchable
open AppFrameTests.Harness

private structure POrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure POrder where
  id : POrderId
  tenantId : AppFrame.UserService.TenantId
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

@[db_write_guard (tenantId)]
private structure PMembership where
  userId : PUserId
  tenantId : AppFrame.UserService.TenantId
  role : String := "member"
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private structure PGlobalItem where
  id : PGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

@[db_primary_key (language, key)]
private structure PTranslation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def orderId1 : POrderId :=
  ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩

private def orderId2 : POrderId :=
  ⟨⟨"33333333-3333-7333-8333-333333333333"⟩⟩

private def userId1 : PUserId :=
  ⟨⟨"44444444-4444-7444-8444-444444444444"⟩⟩

private def globalId1 : PGlobalItemId :=
  ⟨⟨"55555555-5555-7555-8555-555555555555"⟩⟩

@[test "Derived M.Patch keeps PK/version required, makes write guards optional, wraps other fields in Present, and supports M.emptyPatch."]
public def testPatchDerivingAndJson : IO Unit := do
  let p : POrder.Patch := {
    id := orderId1
    tenantId := some tenant1
    version := { value := 3 }
    total := .present 42
  }
  assertTrue "number defaults to absent" (p.number == .absent)
  assertTrue "tags defaults to absent" (p.tags == .absent)
  assertTrue "deletedAt defaults to absent" (p.deletedAt == .absent)
  assertTrue "extractWriteGuardJson? present"
    (Patchable.extractWriteGuardJson? (b := .postgres) (M := POrder) p "tenantId" == some (Lean.toJson tenant1))

  let ts ← Std.Time.Timestamp.now
  let fullOrder : POrder := {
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
  let emptyP := fullOrder.emptyPatch
  assertTrue "emptyPatch copies id" (emptyP.id == orderId1)
  assertTrue "emptyPatch copies tenantId" (emptyP.tenantId == some tenant1)
  assertTrue "emptyPatch copies version" (emptyP.version == { value := 3 })
  assertTrue "emptyPatch sets total absent" (emptyP.total == .absent)
  assertTrue "emptyPatch sets number absent" (emptyP.number == .absent)

  -- JSON round-trip: omitted vs explicit null vs value
  let jsonStr := Lean.toJson p |>.compress
  assertTrue "omits absent fields from JSON" (!(jsonStr.contains "number") && !(jsonStr.contains "tags"))
  let decoded ← match (Lean.fromJson? (Lean.toJson p) : Except String POrder.Patch) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"round-trip decode failed: {e}"
  assertTrue "round-trip equality" (decoded == p)

  -- Nullable field with explicit null decodes to `.present none` / `.present {}`
  let clearJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("version", Lean.toJson ({ value := 0 } : Primitives.Version)),
    ("number", .null),
    ("deletedAt", .null)
  ]
  let decodedClear ← match (Lean.fromJson? clearJson : Except String POrder.Patch) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"clear decode failed: {e}"
  assertTrue "number = null -> present none" (decodedClear.number == .present none)
  assertTrue "deletedAt = null -> present {}" (decodedClear.deletedAt == .present {})

  -- Non-nullable field with explicit null is rejected
  let badTotalJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("version", Lean.toJson ({ value := 0 } : Primitives.Version)),
    ("total", .null)
  ]
  match (Lean.fromJson? badTotalJson : Except String POrder.Patch) with
  | .ok _ => throw <| IO.userError "expected null on non-nullable field 'total' to be rejected"
  | .error _ => pure ()

  -- Omitted optional write guard decodes to `none`
  let unguardedJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("version", Lean.toJson ({ value := 0 } : Primitives.Version)),
    ("total", Lean.toJson (10 : Int64))
  ]
  let decodedUnguarded ← match (Lean.fromJson? unguardedJson : Except String POrder.Patch) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"unguarded decode failed: {e}"
  assertEq "omitted tenantId decodes to none" decodedUnguarded.tenantId none

  -- Missing required version is rejected
  let missingVerJson := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("total", Lean.toJson (10 : Int64))
  ]
  match (Lean.fromJson? missingVerJson : Except String POrder.Patch) with
  | .ok _ => throw <| IO.userError "expected missing required 'version' to be rejected"
  | .error _ => pure ()

@[test "Patchable validation skips absent fields and validates present fields."]
public def testPatchValidation : IO Unit := do
  let okPatch : POrder.Patch := {
    id := orderId1
    tenantId := some tenant1
    version := { value := 0 }
    total := .present 10
  }
  match AppFrame.Validation.validate okPatch with
  | .ok _ => pure ()
  | .errors e => throw <| IO.userError s!"expected valid patch, got {repr e}"

  let badVer : POrder.Patch := {
    id := orderId1
    tenantId := some tenant1
    version := { value := -1 }
    total := .present 10
  }
  match AppFrame.Validation.validate badVer with
  | .ok _ => throw <| IO.userError "expected negative version to fail validation"
  | .errors _ => pure ()

@[test "Patch schema and Zod output match required/optional/nullable rules."]
public def testPatchSchemaAndZod : IO Unit := do
  let zod := AppFrame.SDK.Zod.render (AppFrame.Schema.Schema.schema POrder.Patch)
  assertTrue "id is required (no exactOptional on id)" (!(zod.contains "id: z.exactOptional"))
  assertTrue "version is required (no exactOptional on version)" (!(zod.contains "version: z.exactOptional"))
  assertTrue "total is exactOptional non-nullable" (zod.contains "total: z.exactOptional(z.number().int())")
  assertTrue "number is exactOptional nullable" (zod.contains "number: z.exactOptional(z.string().nullable())")
  assertTrue "deletedAt is exactOptional nullable" (zod.contains "deletedAt: z.exactOptional(" && zod.contains ".nullable())")

@[test "Patch preconditions reject empty batch, oversized batch, duplicate keys, and empty patch."]
public def testPatchPreconditions : IO Unit := do
  match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[] with
  | .error .emptyBatch => pure ()
  | .error e => throw <| IO.userError s!"expected emptyBatch, got {e}"
  | .ok _ => throw <| IO.userError "expected emptyBatch, got ok"

  let p1 : POrder.Patch := { id := orderId1, tenantId := some tenant1, version := { value := 0 }, total := .present 1 }
  let p2 : POrder.Patch := { id := orderId2, tenantId := some tenant1, version := { value := 0 }, total := .present 2 }
  match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1, p2] (limits := { maxBatchSize := 1 }) with
  | .error (.batchTooLarge 2 1) => pure ()
  | .error e => throw <| IO.userError s!"expected batchTooLarge, got {e}"
  | .ok _ => throw <| IO.userError "expected batchTooLarge, got ok"

  match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1, p1] with
  | .error (.duplicateKey _) => pure ()
  | .error e => throw <| IO.userError s!"expected duplicateKey, got {e}"
  | .ok _ => throw <| IO.userError "expected duplicateKey, got ok"

  let emptyItem : POrder.Patch := { id := orderId1, tenantId := some tenant1, version := { value := 0 } }
  match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[emptyItem] with
  | .error (.emptyPatch _) => pure ()
  | .error e => throw <| IO.userError s!"expected emptyPatch, got {e}"
  | .ok _ => throw <| IO.userError "expected emptyPatch, got ok"

@[test "Single-row and multi-row patch SQL plans emit expected UPDATE statements."]
public def testPatchSqlPlanning : IO Unit := do
  let p1 : POrder.Patch := {
    id := orderId1
    tenantId := some tenant1
    version := { value := 1 }
    total := .present 50
  }
  let plan1 ← match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"single plan failed: {e}"
  assertTrue "single-row uses direct UPDATE" (plan1.sql.startsWith "UPDATE \"p_orders\" SET ")
  assertTrue "single-row auto-bumps updatedAt" (plan1.sql.contains "\"updatedAt\" = now()")
  assertTrue "single-row increments version" (plan1.sql.contains "\"version\" = \"version\" + 1")
  assertTrue "single-row checks tenantId in WHERE" (plan1.sql.contains "\"tenantId\" = $")
  assertTrue "single-row checks version in WHERE" (plan1.sql.contains "\"version\" = $")
  assertTrue "single-row returns id and version" (plan1.sql.contains "RETURNING \"id\", \"version\"")

  -- Unguarded single-row patch omits tenantId from WHERE
  let p1Unguarded : POrder.Patch := {
    id := orderId1
    version := { value := 1 }
    total := .present 50
  }
  let plan1Unguarded ← match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1Unguarded] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"unguarded single plan failed: {e}"
  assertTrue "unguarded single-row omits tenantId from WHERE" (!plan1Unguarded.sql.contains "\"tenantId\"")

  let p2 : POrder.Patch := {
    id := orderId2
    tenantId := some tenant1
    version := { value := 2 }
    number := .present (some "INV-2")
    tags := .present ["a", "b,c"]
  }
  let planBatch ← match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1, p2] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"batch plan failed: {e}"
  assertTrue "multi-row uses UPDATE ... FROM unnest(...)"
    (planBatch.sql.contains "FROM unnest($1::uuid[], $2::uuid[], $3::int8[],")
  assertTrue "multi-row uses CASE WHEN for mixed columns" (planBatch.sql.contains "CASE WHEN _v.\"m_")
  assertTrue "multi-row casts array column from text" (planBatch.sql.contains "::text[]")
  assertTrue "multi-row increments version" (planBatch.sql.contains "\"version\" = _t.\"version\" + 1")
  -- Params: k_0, wg_0, ver + mixed number (m, v) + mixed total (m, v) + mixed tags (m, v) = 9 column arrays
  assertEq "multi-row column-array param count" planBatch.params.size 9
  match planBatch.plan.diagnostics? with
  | some factory =>
    let diags ← IO.ofExcept <| (factory #[0, 1]).mapError (IO.userError ∘ toString)
    let some diag := diags[0]? | throw <| IO.userError "expected diagnostic statement"
    assertTrue "multi-row diagnostic uses JOIN unnest"
      (diag.sql.contains "JOIN unnest($1::uuid[], $2::uuid[]) AS _v(\"k_0\", \"wg_0\")")
    assertEq "multi-row diagnostic binds 2 column arrays" diag.binds.size 2
  | none => throw <| IO.userError "expected diagnostic SQL for versioned patch model"

  -- Mixed guarded + unguarded batch uses (_v."wg_0" IS NULL OR _t."tenantId" = _v."wg_0")
  let planMixedWg ← match AppFrame.Planning.planPatch (target := .postgres) (M := POrder) #[p1Unguarded, p2] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"mixed wg batch plan failed: {e}"
  assertTrue "mixed wg batch uses IS NULL OR equality"
    (planMixedWg.sql.contains "(_v.\"wg_0\" IS NULL OR _t.\"tenantId\" = _v.\"wg_0\")")

  -- Composite PK + tenantId deduplication (PMembership has userId + tenantId as PK)
  let pm : PMembership.Patch := { userId := userId1, tenantId := tenant1, role := .present "admin" }
  let pmPlan ← match AppFrame.Planning.planPatch (target := .postgres) (M := PMembership) #[pm] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"membership plan failed: {e}"
  assertTrue "unversioned RETURNING only PK" (pmPlan.sql.endsWith "RETURNING \"userId\", \"tenantId\"")
  assertTrue "identity columns deduplicated (only 3 params: role, userId, tenantId)" (pmPlan.params.size == 3)

  -- Global unversioned model
  let pg : PGlobalItem.Patch := { id := globalId1, code := .present "X1" }
  let pgPlan ← match AppFrame.Planning.planPatch (target := .postgres) (M := PGlobalItem) #[pg] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"global plan failed: {e}"
  assertTrue "global unversioned RETURNING id" (pgPlan.sql.endsWith "RETURNING \"id\"")

  -- Explicit @[db_primary_key (language, key)] unversioned model
  let pt : PTranslation.Patch := { language := ⟨"en"⟩, key := "hello", value := .present "Hi" }
  let ptPlan ← match AppFrame.Planning.planPatch (target := .postgres) (M := PTranslation) #[pt] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"translation plan failed: {e}"
  assertTrue "translation RETURNING composite PK" (ptPlan.sql.endsWith "RETURNING \"language\", \"key\"")

end AppFrameTests.Repository.Patchable
