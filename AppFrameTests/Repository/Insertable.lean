module

import AppFrame.Postgres

import AppFrame
import AppFrame.Postgres
import AppFrame.Planning
import AppFrame.SDK.Zod
import AppFrame.UserService
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Insertable

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrameTests.Harness

private structure TOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure TUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure TGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure TOrder where
  id : TOrderId
  tenantId : AppFrame.UserService.TenantId
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

@[db_write_guard (tenantId)]
private structure TMembership where
  userId : TUserId
  tenantId : AppFrame.UserService.TenantId
  role : String := "member"
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure TGlobalItem where
  id : TGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

/-- Composite primary key declared explicitly, since the field names do not end with `Id`. -/
@[db_primary_key (language, key)]
private structure TTranslation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def orderId1 : TOrderId :=
  ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩

private def userId1 : TUserId :=
  ⟨⟨"33333333-3333-7333-8333-333333333333"⟩⟩

@[test "Single-column PK inserts apply defaults and follow the JSON null/omit rules."]
public def testSinglePkInsertAndJson : IO Unit := do
  let ins : TOrder.Insert := { tenantId := tenant1 }
  assertTrue "default total is 0" (ins.total == 0)
  assertTrue "default tags is empty" (ins.tags == [])
  assertTrue "default id is absent" (ins.id == .absent)
  assertTrue "extractKey? is none when id omitted" ((Insertable.extractKey? (b := .postgres) (M := TOrder) ins).isNone)
  assertTrue "extractWriteGuardJson? present" (Insertable.extractWriteGuardJson? (b := .postgres) (M := TOrder) ins "tenantId" == some (Lean.toJson tenant1))

  -- JSON round-trip with omitted optional/defaulted fields
  let minimalJson := Lean.Json.mkObj [("tenantId", Lean.toJson tenant1)]
  let decodedMinimal ← match (Lean.fromJson? minimalJson : Except String TOrder.Insert) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"minimal decode failed: {e}"
  assertEq "minimal decoded matches Lean default" decodedMinimal ins

  -- Explicit `null` accepted on optional columns (id, number, createdAt, updatedAt, deletedAt).
  -- Without `@[db_default]`, plain nullable columns (`number`, `deletedAt`) use `Option T` / `DeletedAt`.
  let explicitNullJson := Lean.Json.mkObj [
    ("id", .null),
    ("tenantId", Lean.toJson tenant1),
    ("number", .null),
    ("createdAt", .null),
    ("updatedAt", .null),
    ("deletedAt", .null)
  ]
  let decodedNull ← match (Lean.fromJson? explicitNullJson : Except String TOrder.Insert) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"explicit null decode failed: {e}"
  assertEq "explicit null on optional cols matches default" decodedNull ins
  assertTrue "plain nullable cols default to none/{}" (ins.number == none && ins.deletedAt == {})

  -- Explicit `null` rejected on non-nullable defaulted fields (total, tags)
  let nullTotalJson := Lean.Json.mkObj [
    ("tenantId", Lean.toJson tenant1),
    ("total", .null)
  ]
  match (Lean.fromJson? nullTotalJson : Except String TOrder.Insert) with
  | .ok _ => throw <| IO.userError "expected explicit null on non-nullable `total` to fail"
  | .error _ => pure ()

  let nullTagsJson := Lean.Json.mkObj [
    ("tenantId", Lean.toJson tenant1),
    ("tags", .null)
  ]
  match (Lean.fromJson? nullTagsJson : Except String TOrder.Insert) with
  | .ok _ => throw <| IO.userError "expected explicit null on non-nullable `tags` to fail"
  | .error _ => pure ()

  -- Missing required tenantId fails
  let missingTenant := Lean.Json.mkObj []
  match (Lean.fromJson? missingTenant : Except String TOrder.Insert) with
  | .ok _ => throw <| IO.userError "expected missing tenantId to fail"
  | .error _ => pure ()

@[test "Generated insert structs validate tenant IDs and expose the insert schema."]
public def testValidationAndSchema : IO Unit := do
  let badTenant : AppFrame.UserService.TenantId := ⟨⟨"not-a-uuid"⟩⟩
  let badIns : TOrder.Insert := { tenantId := badTenant }
  match AppFrame.Validation.validate badIns with
  | .ok _ => throw <| IO.userError "expected validation failure for invalid tenant UUID"
  | .errors errs =>
    assertTrue "validation error targets tenantId" (errs.any fun e => e.field == some "tenantId")

  let schemaExpr := AppFrame.Schema.Schema.schema TOrder.Insert
  match schemaExpr with
  | .named name (.object fields _) =>
    assertEq "schema name is TOrderInsert" name "TOrderInsert"
    let idField? := fields.find? fun (k, _, _) => k == "id"
    let tenantField? := fields.find? fun (k, _, _) => k == "tenantId"
    let totalField? := fields.find? fun (k, _, _) => k == "total"
    assertTrue "id is optional in schema" (idField?.map (·.2.2) == some true)
    assertTrue "tenantId is required in schema" (tenantField?.map (·.2.2) == some false)
    assertTrue "total (defaulted) is optional in schema" (totalField?.map (·.2.2) == some true)

    let isNullable : AppFrame.Schema.SchemaExpr → Bool
      | .nullable _ => true
      | _ => false
    let fieldIsNullable (name : String) : Bool :=
      match fields.find? (fun (k, _, _) => k == name) with
      | some (_, expr, _) => isNullable expr
      | none => false
    -- Nullable optionals (`Option T`, `DeletedAt`) and DB-defaulted columns accept `null`.
    assertTrue "id accepts null" (fieldIsNullable "id")
    assertTrue "number accepts null" (fieldIsNullable "number")
    assertTrue "deletedAt accepts null" (fieldIsNullable "deletedAt")
    -- Non-nullable defaulted columns reject `null` (the decoder rejects it too).
    assertTrue "total rejects null" (!fieldIsNullable "total")
    assertTrue "tenantId rejects null" (!fieldIsNullable "tenantId")

    let rendered := AppFrame.SDK.Zod.render (AppFrame.Schema.Schema.schema TOrder.Insert)
    assertTrue "rendered id is nullable without nested optional"
      (rendered.contains "id: z.exactOptional(z.uuidv7().brand<\"TOrderId\">().nullable())")
    assertTrue "rendered number is nullable" (rendered.contains "number: z.exactOptional(z.string().nullable())")
    assertTrue "rendered total is not nullable" (rendered.contains "total: z.exactOptional(z.number().int())")
  | _ => throw <| IO.userError "expected named object schema for TOrderInsert"

@[test "Batch insert SQL uses UNNEST column arrays, handles mixed defaults, and checks preconditions."]
public def testPlanInsertAndPreconditions : IO Unit := do
  let ins1 : TOrder.Insert := { tenantId := tenant1, number := some "ORD-1", total := 42, tags := ["a", "b,c"] }
  let ins2 : TOrder.Insert := { id := orderId1, tenantId := tenant1, total := 99, tags := [] }

  let plan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[ins1, ins2] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planInsert failed: {e}"
  assertTrue "SQL contains INSERT INTO" (plan.sql.contains "INSERT INTO \"t_orders\"")
  assertTrue "SQL uses FROM unnest(...)" (plan.sql.contains "FROM unnest($1::boolean[], $2::uuid[],")
  assertTrue "SQL emits CASE WHEN with uuidv7() for mixed id"
    (plan.sql.contains "CASE WHEN _v.\"m_0\" THEN _v.\"v_0\" ELSE uuidv7() END")
  assertTrue "SQL casts array column from text" (plan.sql.contains "_v.\"v_4\"::text[]")
  assertTrue "SQL omits all-absent createdAt/updatedAt from INSERT"
    (!plan.sql.contains "\"createdAt\"" && !plan.sql.contains "\"updatedAt\"")
  assertTrue "SQL does not include version column" (!plan.sql.contains "\"version\"")
  assertTrue "SQL contains RETURNING \"id\"" (plan.sql.endsWith "RETURNING \"id\"")
  -- Active columns: mixed id (m_0, v_0) + all-present tenantId, number, total, tags, deletedAt = 7 column-array params
  assertEq "bound param count" plan.params.size 7
  assertEq "id mask array" plan.params[0]?
    (some (AppFrame.Sql.SqlValue.array #[.bool false, .bool true] (some "bool")))
  assertEq "tags array binds PG array literals" plan.params[5]?
    (some (AppFrame.Sql.SqlValue.array #[.text "{\"a\",\"b,c\"}", .text "{}"] (some "text")))

  -- SQL shape and param count are invariant to batch size when column presence matches
  let singlePlan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[ins1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"single planInsert failed: {e}"
  let doublePlan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[ins1, { ins1 with total := 100 }] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"double planInsert failed: {e}"
  assertEq "SQL is invariant to batch size" singlePlan.sql doublePlan.sql
  assertEq "param count is invariant to batch size" singlePlan.params.size doublePlan.params.size

  -- planInsertReturning returns all columns including version
  let retPlan ← match AppFrame.Planning.planInsertReturning (target := .postgres) (M := TOrder) #[ins1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planInsertReturning failed: {e}"
  assertTrue "RETURNING includes version" (retPlan.sql.contains "\"version\"")

  -- Empty batch error
  match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[] with
  | .error .emptyBatch => pure ()
  | .error e => throw <| IO.userError s!"expected emptyBatch, got {e}"
  | .ok _ => throw <| IO.userError "expected emptyBatch, got ok"

  -- Batch too large error
  match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[ins1, ins2] { maxBatchSize := 1 } with
  | .error (.batchTooLarge 2 1) => pure ()
  | .error e => throw <| IO.userError s!"expected batchTooLarge 2 1, got {e}"
  | .ok _ => throw <| IO.userError "expected batchTooLarge 2 1, got ok"

  -- Duplicate key error
  match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[ins2, ins2] with
  | .error (.duplicateKey _) => pure ()
  | .error e => throw <| IO.userError s!"expected duplicateKey, got {e}"
  | .ok _ => throw <| IO.userError "expected duplicateKey, got ok"

@[test "Composite keys derive keys correctly, and non-tenant models omit owner tenant JSON."]
public def testCompositePkAndNonTenant : IO Unit := do
  let m1 : TMembership.Insert := { userId := userId1, tenantId := tenant1 }
  let m2 : TMembership.Insert := { userId := userId1, tenantId := tenant1, role := "admin" }
  let expectedKey : TMembership.PK := { userId := userId1, tenantId := tenant1 }
  assertTrue "composite extractKey?" (Insertable.extractKey? (b := .postgres) (M := TMembership) m1 == some expectedKey)

  let plan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TMembership) #[m1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"composite planInsert failed: {e}"
  assertTrue "composite RETURNING lists both PKs" (plan.sql.endsWith "RETURNING \"userId\", \"tenantId\"")

  match AppFrame.Planning.planInsert (target := .postgres) (M := TMembership) #[m1, m2] with
  | .error (.duplicateKey _) => pure ()
  | .error e => throw <| IO.userError s!"expected composite duplicateKey, got {e}"
  | .ok _ => throw <| IO.userError "expected composite duplicateKey, got ok"

  let g1 : TGlobalItem.Insert := { id := .present ⟨⟨"44444444-4444-7444-8444-444444444444"⟩⟩, code := "G1" }
  assertTrue "non-guarded extractWriteGuardJson? is none"
    (Insertable.extractWriteGuardJson? (b := .postgres) (M := TGlobalItem) g1 "tenantId" == none)

@[test "Explicit composite PKs feed the table schema and round-trip through RETURNING."]
public def testExplicitPrimaryKey : IO Unit := do
  let schema := AppFrame.Sql.Table.schema (b := .postgres) TTranslation
  assertEq "db_primary_key drives TableSchema.primaryKey" schema.primaryKey ["language", "key"]
  assertTrue "db_primary_key flags ColumnDefs"
    ((schema.columns.filter (·.primaryKey)).map (·.name) == ["language", "key"])

  let t1 : TTranslation.Insert := { language := ⟨"en"⟩, key := "greeting", value := "Hello" }
  let expectedKey : TTranslation.PK := { language := ⟨"en"⟩, key := "greeting" }
  assertTrue "explicit composite extractKey?" (Insertable.extractKey? (b := .postgres) (M := TTranslation) t1 == some expectedKey)

  let plan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TTranslation) #[t1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"translation planInsert failed: {e}"
  assertTrue "insert lists all columns" (plan.sql.contains "(\"language\", \"key\", \"value\")")
  assertTrue "RETURNING lists explicit PK" (plan.sql.endsWith "RETURNING \"language\", \"key\"")
  assertEq "bound param count" plan.params.size 3

  let t2 : TTranslation.Insert := { language := ⟨"fi"⟩, key := "greeting", value := "Hei" }
  match AppFrame.Planning.planInsert (target := .postgres) (M := TTranslation) #[t2, t2] with
  | .error (.duplicateKey _) => pure ()
  | .error e => throw <| IO.userError s!"expected duplicateKey, got {e}"
  | .ok _ => throw <| IO.userError "expected duplicateKey, got ok"

  let retPlan ← match AppFrame.Planning.planInsertReturning (target := .postgres) (M := TTranslation) #[t1] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"translation planInsertReturning failed: {e}"
  assertTrue "returning plan selects all columns"
    (retPlan.sql.endsWith "RETURNING \"language\", \"key\", \"value\"")
  let row : AppFrame.Sql.SqlRow :=
    { columns := #[("language", .text "en"), ("key", .text "greeting"), ("value", .text "Hello")] }
  let expectedRow : TTranslation := { language := ⟨"en"⟩, key := "greeting", value := "Hello" }
  match retPlan.plan.decodeResult #[(some 0, row)] with
  | .ok rows => assertTrue "returning decodes the full row" (rows == #[expectedRow])
  | .error e => throw <| IO.userError s!"returning decode failed: {e}"

  let mappedPlan : InsertPlan String := (fun (t : TTranslation) => s!"{t.language.value}:{t.key}={t.value}") <$> retPlan
  assertEq "Functor preserves InsertPlan sql" mappedPlan.sql retPlan.sql
  assertTrue "Functor preserves InsertPlan params" (mappedPlan.params == retPlan.params)
  match mappedPlan.plan.decodeResult #[(some 0, row)] with
  | .ok rows => assertTrue "Functor maps decoded rows" (rows == #["en:greeting=Hello"])
  | .error e => throw <| IO.userError s!"mapped InsertPlan decode failed: {e}"

@[test "`DbKeys` derives nominal keys and `PKV` decodes the key plus version."]
public def testDerivedKeys : IO Unit := do
  -- `DbKeys` generates a nominal `TTranslationPK` and a `TOrderPK` even for a single PK column.
  let t : TTranslation := { language := ⟨"en"⟩, key := "greeting", value := "Hello" }
  assertEq "Keys.pkColumns"
    (AppFrame.Repository.Keys.pkColumns (M := TTranslation)) ["language", "key"]
  assertTrue "Keys.pkExtract?"
    (AppFrame.Repository.Keys.pkExtract? (M := TTranslation) t == some (⟨⟨"en"⟩, "greeting"⟩ : TTranslation.PK))

  let ins : TOrder.Insert := { tenantId := tenant1, id := orderId1 }
  assertTrue "Insertable.Key is M.PK"
    (Insertable.extractKey? (b := .postgres) (M := TOrder) ins == some (⟨orderId1⟩ : TOrder.PK))

  -- Full model converts via `M.toInsert` and coerces directly to `M.Insert` (dropping `version`).
  let ts : Std.Time.Timestamp := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1700000000
  let fullOrder : TOrder := {
    id := orderId1
    tenantId := tenant1
    number := some "ORD-FULL"
    total := 77
    tags := ["vip"]
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
    deletedAt := {}
    version := ⟨5⟩
  }
  let coercedIns : TOrder.Insert := fullOrder
  assertEq "Coe matches toInsert" coercedIns fullOrder.toInsert
  assertEq "toInsert preserves id" coercedIns.id (.present orderId1)
  assertEq "toInsert preserves number" coercedIns.number (some "ORD-FULL")
  assertEq "toInsert preserves deletedAt" coercedIns.deletedAt {}
  let fullPlan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TOrder) #[fullOrder] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planInsert on coerced model failed: {e}"
  assertTrue "coerced model binds all 8 insertable columns (no DEFAULT)" (!fullPlan.sql.contains "DEFAULT")
  assertEq "coerced model bound param count" fullPlan.params.size 8

@[db_default literal "auto-tag"]
private structure TAutoTag where
  value : String
  deriving DbColumn, BEq, DecidableEq

@[db_default (status := literal "draft", note := literal "auto-note")]
private structure TDefaultedItem where
  id : TGlobalItemId
  status : String
  note : Option String := none
  autoTag : TAutoTag
  plainNote : Option String := none
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

@[test "`@[db_default]` drives DbTable defaults and wraps only defaulted fields in `Present`."]
public def testDbDefaultAttribute : IO Unit := do
  -- `DbTable` picks up both field-level and type-level `@[db_default]`.
  let table := AppFrame.Sql.Table.schema (b := .postgres) TDefaultedItem
  let colDefault (name : String) : Option AppFrame.Sql.DefaultSpec :=
    (table.columns.find? (·.name == name)).bind (·.defaultSpec)
  assertEq "status defaultSpec" (colDefault "status") (some (.common (.text "draft")))
  assertEq "note defaultSpec" (colDefault "note") (some (.common (.text "auto-note")))
  assertEq "autoTag defaultSpec" (colDefault "autoTag") (some (.common (.text "auto-tag")))
  assertEq "plainNote has no defaultSpec" (colDefault "plainNote") none

  -- Omitted JSON -> `.absent` on all PG-defaulted columns (`status`, `note`, `autoTag`).
  let minimalJson := Lean.Json.mkObj []
  let decodedMin ← match (Lean.fromJson? minimalJson : Except String TDefaultedItem.Insert) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"minimal decode failed: {e}"
  assertTrue "status defaults to .absent" (decodedMin.status == .absent)
  assertTrue "note defaults to .absent" (decodedMin.note == .absent)
  assertTrue "autoTag defaults to .absent" (decodedMin.autoTag == .absent)
  assertTrue "plainNote is plain none" (decodedMin.plainNote == none)
  assertTrue "omitted note is absent from JSON"
    ((Lean.toJson decodedMin).getObjVal? "note" |>.toOption |>.isNone)

  -- Explicit `null` on nullable DB-defaulted `note` -> `.present none` (binds SQL `NULL`),
  -- while explicit `null` on non-nullable DB-defaulted `status` -> `.absent` (SQL `DEFAULT`).
  let nullJson := Lean.Json.mkObj [("status", .null), ("note", .null)]
  let decodedNull ← match (Lean.fromJson? nullJson : Except String TDefaultedItem.Insert) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"null decode failed: {e}"
  assertTrue "status null -> .absent" (decodedNull.status == .absent)
  assertTrue "note null -> .present none" (decodedNull.note == .present none)
  assertTrue "explicit null on note round-trips as JSON null"
    (((Lean.toJson decodedNull).getObjVal? "note" |>.toOption) == some .null)

  -- SQL planning: omitted DB-defaulted cols are omitted from INSERT (only `plainNote` bound -> 1 array param),
  -- explicit `.present none` binds a null-element array (`note` + `plainNote` -> 2 array params).
  let minPlan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TDefaultedItem) #[decodedMin] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"minPlan failed: {e}"
  assertEq "omitted DB-defaulted cols omitted from INSERT (only plainNote bound)" minPlan.params.size 1

  let nullPlan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TDefaultedItem) #[decodedNull] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"nullPlan failed: {e}"
  assertEq "explicit null on nullable DB-defaulted col binds null array" nullPlan.params.size 2
  assertEq "note param binds text array with null" nullPlan.params[0]?
    (some (AppFrame.Sql.SqlValue.array #[.null] (some "text")))

  -- `PKV` embeds the primary key plus the `version` column.
  assertEq "versionColumn"
    (AppFrame.Repository.Keys.Versioned.versionColumn (M := TOrder)) "version"
  let row : AppFrame.Sql.SqlRow :=
    { columns := #[("id", .uuid "22222222-2222-7222-8222-222222222222"), ("version", .int64 7)] }
  let pkv ← match AppFrame.Repository.KeysSql.Versioned.pkvDecodeRow (b := .postgres) (M := TOrder) row with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"PKV decode failed: {e}"
  assertTrue "pkOfPKV"
    (AppFrame.Repository.Keys.Versioned.pkOfPKV (M := TOrder) pkv == (⟨orderId1⟩ : TOrder.PK))
  assertEq "PKV version value" pkv.version.value 7

@[db_default (id := none, autoTag := none)]
private structure TUnsetDefaultItem where
  id : TGlobalItemId
  parentId : TGlobalItemId
  autoTag : TAutoTag
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

@[test "`@[db_default (field := none)]` unsets type defaults and FKs ignore type defaults."]
public def testDbDefaultUnsetAndFk : IO Unit := do
  let table := AppFrame.Sql.Table.schema (b := .postgres) TUnsetDefaultItem
  let colDefault (name : String) : Option AppFrame.Sql.DefaultSpec :=
    (table.columns.find? (·.name == name)).bind (·.defaultSpec)
  assertEq "unset id defaultSpec" (colDefault "id") none
  assertEq "FK parentId has no defaultSpec" (colDefault "parentId") none
  assertEq "unset autoTag defaultSpec" (colDefault "autoTag") none

  -- All three fields are plain required fields on `TUnsetDefaultItem.Insert` (not `Present`).
  let ins : TUnsetDefaultItem.Insert :=
    { id := ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩
      parentId := ⟨⟨"22222222-2222-7222-8222-222222222222"⟩⟩
      autoTag := ⟨"manual"⟩ }
  let plan ← match AppFrame.Planning.planInsert (target := .postgres) (M := TUnsetDefaultItem) #[ins] with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planInsert on TUnsetDefaultItem failed: {e}"
  assertEq "all 3 unset/FK columns bind params (no DEFAULT)" plan.params.size 3

end AppFrameTests.Repository.Insertable
