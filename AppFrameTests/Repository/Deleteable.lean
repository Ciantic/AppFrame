module

import AppFrame.Postgres

import AppFrame
import AppFrame.Postgres
import AppFrame.Planning
import AppFrame.SDK.Zod
import AppFrame.UserService
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Deleteable

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Deleteable
open AppFrameTests.Harness

private structure DOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure DOrder where
  id : DOrderId
  tenantId : AppFrame.UserService.TenantId
  number : Option String := none
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbDeleteable, BEq, Repr

@[db_write_guard (tenantId)]
private structure DTenantNote where
  id : DGlobalItemId
  tenantId : AppFrame.UserService.TenantId
  body : String
  deletedAt : Primitives.DeletedAt := {}
  deriving DbTable, DbKeys, DbDeleteable, BEq, Repr

@[db_primary_key (userId, tenantId), db_write_guard (tenantId)]
private structure DMembership where
  userId : DUserId
  tenantId : AppFrame.UserService.TenantId
  role : String := "member"
  deriving DbTable, DbKeys, DbDeleteable, BEq, Repr

private structure DGlobalVersioned where
  id : DGlobalItemId
  code : String
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbDeleteable, BEq, Repr

@[db_primary_key (language, key)]
private structure DTranslation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbDeleteable, BEq, Repr

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def orderId1 : DOrderId :=
  ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩

private def orderId2 : DOrderId :=
  ⟨⟨"33333333-3333-7333-8333-333333333333"⟩⟩

private def userId1 : DUserId :=
  ⟨⟨"44444444-4444-7444-8444-444444444444"⟩⟩

private def globalId1 : DGlobalItemId :=
  ⟨⟨"55555555-5555-7555-8555-555555555555"⟩⟩

private def globalId2 : DGlobalItemId :=
  ⟨⟨"66666666-6666-7666-8666-666666666666"⟩⟩

@[test "Derived M.Delete includes optional write guards, deduplicates PK write guards, and derives Validatable."]
public def testDeleteTypesAndValidation : IO Unit := do
  let d : DOrder.Delete := { id := orderId1, tenantId := some tenant1, version := { value := 3 } }
  assertEq "Delete extracts PK" (Deleteable.extractKey (b := .postgres) (M := DOrder) d).id orderId1
  assertTrue "Delete validates" (AppFrame.Validation.validate d).isOk

  let dNote : DTenantNote.Delete := { id := globalId1, tenantId := some tenant1 }
  assertEq "DTenantNote.Delete extracts PK" (Deleteable.extractKey (b := .postgres) (M := DTenantNote) dNote).id globalId1
  assertTrue "DTenantNote.Delete validates" (AppFrame.Validation.validate dNote).isOk

  -- When tenantId is already part of composite PK, Delete aliases PK without duplicate fields
  let memPk : DMembership.PK := { userId := userId1, tenantId := tenant1 }
  let memDel : DMembership.Delete := memPk
  assertEq "composite PK tenantId deduplicated" memDel.tenantId tenant1
  assertEq "pkColumns count for DMembership" (Deleteable.pkColumns (b := .postgres) DMembership).length 2
  assertEq "separate writeGuardColumns count for DMembership" (Deleteable.writeGuardColumns (b := .postgres) DMembership).length 0

@[test "Derived M.Delete, M.toDelete, JSON round-trip, and required-field rejection."]
public def testDeleteDerivingAndJson : IO Unit := do
  let nowTs ← Std.Time.Timestamp.now
  let order : DOrder := {
    id := orderId1
    tenantId := tenant1
    number := some "ORD-1"
    deletedAt := { value := some nowTs }
    version := { value := 5 }
  }
  let del := order.toDelete
  assertEq "toDelete id" del.id orderId1
  assertEq "toDelete tenantId" del.tenantId (some tenant1)
  assertEq "toDelete version" del.version.value 5

  let json := Lean.toJson del
  assertTrue "JSON omits deletedAt" (json.getObjVal? "deletedAt" |>.toOption.isNone)
  let decoded ← IO.ofExcept <| (Lean.fromJson? json : Except String DOrder.Delete)
  assertEq "JSON round-trip" decoded del

  let missingVersion := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1)
  ]
  assertTrue "missing version rejected"
    ((Lean.fromJson? missingVersion : Except String DOrder.Delete).toOption.isNone)

  let missingTenant := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("version", Lean.toJson (5 : Int))
  ]
  let decodedUnguarded ← IO.ofExcept <| (Lean.fromJson? missingTenant : Except String DOrder.Delete)
  assertEq "omitted tenantId decodes to none" decodedUnguarded.tenantId none

  let nullVersion := Lean.Json.mkObj [
    ("id", Lean.toJson orderId1),
    ("tenantId", Lean.toJson tenant1),
    ("version", .null)
  ]
  assertTrue "null version rejected"
    ((Lean.fromJson? nullVersion : Except String DOrder.Delete).toOption.isNone)

@[test "Single-row and batch DELETE SQL rendering ignores deletedAt and handles optional write guards."]
public def testRenderDeleteSql : IO Unit := do
  let d1 : DOrder.Delete := { id := orderId1, tenantId := some tenant1, version := { value := 2 } }
  let d2 : DOrder.Delete := { id := orderId2, tenantId := some tenant1, version := { value := 7 } }

  let single ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1]).mapError (IO.userError ∘ toString)
  assertTrue "single DELETE FROM" (single.sql.startsWith "DELETE FROM \"d_orders\" WHERE ")
  assertTrue "single has id, tenantId, version"
    (single.sql.contains "\"id\" = $1" && single.sql.contains "\"tenantId\" = $2" &&
     single.sql.contains "\"version\" = $3")
  assertTrue "single RETURNING id" (single.sql.endsWith "RETURNING \"id\"")
  assertTrue "single ignores deletedAt" (!single.sql.contains "deletedAt")
  assertEq "single params count" single.params.size 3

  let d1Unguarded : DOrder.Delete := { id := orderId1, version := { value := 2 } }
  let singleUnguarded ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1Unguarded]).mapError (IO.userError ∘ toString)
  assertTrue "unguarded single DELETE omits tenantId" (!singleUnguarded.sql.contains "\"tenantId\"")
  assertEq "unguarded single params count" singleUnguarded.params.size 2

  let batch ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1, d2]).mapError (IO.userError ∘ toString)
  assertTrue "batch uses DELETE ... USING unnest(...)"
    (batch.sql.contains "DELETE FROM \"d_orders\" AS _t USING unnest($1::uuid[], $2::uuid[], $3::int8[]) AS _v(\"k_0\", \"wg_0\", \"ver\")")
  assertTrue "batch ignores deletedAt" (!batch.sql.contains "deletedAt")
  assertEq "batch params count (3 column arrays)" batch.params.size 3
  match batch.plan.diagnostics? with
  | some factory =>
    let diags ← IO.ofExcept <| (factory #[0, 1]).mapError (IO.userError ∘ toString)
    let some diag := diags[0]? | throw <| IO.userError "expected diagnostic statement"
    assertTrue "multi-row diagnostic uses JOIN unnest"
      (diag.sql.contains "JOIN unnest($1::uuid[], $2::uuid[]) AS _v(\"k_0\", \"wg_0\")")
    assertEq "multi-row diagnostic binds 2 column arrays" diag.binds.size 2
  | none => throw <| IO.userError "expected diagnostic SQL for versioned delete model"

  let mixedBatch ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1Unguarded, d2]).mapError (IO.userError ∘ toString)
  assertTrue "mixed wg batch uses IS NULL OR equality"
    (mixedBatch.sql.contains "(_v.\"wg_0\" IS NULL OR _t.\"tenantId\" = _v.\"wg_0\")")

  let gv1 : DGlobalVersioned.Delete := { id := globalId1, version := { value := 1 } }
  let gvPlan ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DGlobalVersioned) #[gv1]).mapError (IO.userError ∘ toString)
  assertTrue "global versioned DELETE"
    (gvPlan.sql == "DELETE FROM \"d_global_versioneds\" WHERE \"id\" = $1 AND \"version\" = $2 RETURNING \"id\"")

  let tr1 : DTranslation.Delete := { language := ⟨"en"⟩, key := "hello" }
  let trPlan ← IO.ofExcept <| (AppFrame.Planning.planDelete (target := .postgres) (M := DTranslation) #[tr1]).mapError (IO.userError ∘ toString)
  assertTrue "composite PK unversioned DELETE"
    (trPlan.sql == "DELETE FROM \"d_translations\" WHERE \"language\" = $1 AND \"key\" = $2 RETURNING \"language\", \"key\"")

@[test "Batch preconditions reject empty, oversized, and duplicate-key delete batches."]
public def testDeletePreconditions : IO Unit := do
  match AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[] with
  | .error .emptyBatch => pure ()
  | .error err => throw <| IO.userError s!"expected emptyBatch, got {err}"
  | .ok _ => throw <| IO.userError "expected emptyBatch, got ok"

  let d1 : DOrder.Delete := { id := orderId1, tenantId := some tenant1, version := { value := 0 } }
  let d1Dup : DOrder.Delete := { id := orderId1, tenantId := some tenant1, version := { value := 1 } }
  match AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1, d1Dup] with
  | .error (.duplicateKey _) => pure ()
  | .error err => throw <| IO.userError s!"expected duplicateKey, got {err}"
  | .ok _ => throw <| IO.userError "expected duplicateKey, got ok"

  let d2 : DOrder.Delete := { id := orderId2, tenantId := some tenant1, version := { value := 0 } }
  match AppFrame.Planning.planDelete (target := .postgres) (M := DOrder) #[d1, d2] (limits := { maxBatchSize := 1 }) with
  | .error (.batchTooLarge 2 1) => pure ()
  | .error err => throw <| IO.userError s!"expected batchTooLarge, got {err}"
  | .ok _ => throw <| IO.userError "expected batchTooLarge, got ok"

@[test "WriteGuards and Schema/Zod output for M.Delete."]
public def testWriteGuardsAndSchema : IO Unit := do
  let checkTenant : AppFrame.Sql.WriteGuards DOrder ["tenantId"] := inferInstance
  let checkGlobal : AppFrame.Sql.WriteGuards DGlobalVersioned [] := inferInstance
  let _ := (checkTenant, checkGlobal)

  let s := AppFrame.Schema.Schema.schema DOrder.Delete
  let reg : AppFrame.Schema.SchemaRegistry := match s with
    | .named name inner _ => { defs := #[{ name, definition := inner }] }
    | other => { defs := #[{ name := "DOrderDelete", definition := other }] }
  let zodStr := AppFrame.SDK.Zod.emitSchemasModule (reg := reg)
  assertTrue "Zod has id" (zodStr.contains "id:")
  assertTrue "Zod has tenantId" (zodStr.contains "tenantId:")
  assertTrue "Zod has version" (zodStr.contains "version:")
  assertTrue "Zod has no deletedAt" (!zodStr.contains "deletedAt")

end AppFrameTests.Repository.Deleteable
