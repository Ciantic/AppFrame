module

import AppFrame
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.Postgres

open AppFrameTests.Harness

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.DbColumn

private structure JsonOnlyItem where
  label : String
  deriving Lean.ToJson, Lean.FromJson, BEq

private structure AddressJsonb where
  street : String
  city : String
  deriving AppFrame.DbColumn

private structure SingleFieldNote where
  note : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Payload, AppFrame.Postgres.Column

private structure CustomerWithAddress where
  id : AppFrame.Primitives.UuidV7
  address : AddressJsonb
  note : SingleFieldNote
  deriving AppFrame.DbTable

@[test "To and from SQL value."]
public def testToAndFromSqlValue : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let email : AppFrame.Primitives.EmailAddress := ⟨"billing@example.com"⟩
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := ⟨ts⟩
  let deletedAt : AppFrame.Primitives.DeletedAt := {}
  let deletedAtSet : AppFrame.Primitives.DeletedAt := ⟨some ts⟩
  let wrappedEmail : ContactEmailWrapper := ⟨email⟩

  assertTrue "ToSqlValue Uuid" (AppFrame.Postgres.toSqlValue uuid == .uuid uuid.value)
  assertTrue "ToSqlValue EmailAddress" (AppFrame.Postgres.toSqlValue email == .text email.value)
  assertTrue "ToSqlValue Version" (AppFrame.Postgres.toSqlValue version == .int64 0)
  assertTrue "ToSqlValue CreatedAt" (AppFrame.Postgres.toSqlValue createdAt == .timestamptz "1970-01-01T00:00:00Z")
  assertTrue "ToSqlValue DeletedAt none" (AppFrame.Postgres.toSqlValue deletedAt == .null)
  assertTrue "ToSqlValue DeletedAt some" (AppFrame.Postgres.toSqlValue deletedAtSet == .timestamptz "1970-01-01T00:00:00Z")
  assertTrue "ToSqlValue derived Primitive" (AppFrame.Postgres.toSqlValue wrappedEmail == .text email.value)

  assertTrue "FromSqlValue Uuid" ((AppFrame.Postgres.fromSqlValue (.uuid uuid.value) |>.toOption) == some uuid)
  assertTrue "FromSqlValue EmailAddress" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some email)
  assertTrue "FromSqlValue Version" ((AppFrame.Postgres.fromSqlValue (.int64 3) |>.toOption) == some (⟨3⟩ : AppFrame.Primitives.Version))
  assertTrue "FromSqlValue CreatedAt" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some createdAt)
  assertTrue "FromSqlValue DeletedAt null" ((AppFrame.Postgres.fromSqlValue .null |>.toOption) == some deletedAt)
  assertTrue "FromSqlValue DeletedAt some" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some deletedAtSet)
  assertTrue "FromSqlValue derived Primitive" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some wrappedEmail)

  assertTrue "PgType List String" (AppFrame.Postgres.PgType.pgType (List String) == .array .text)
  assertTrue "PgType Array Int32" (AppFrame.Postgres.PgType.pgType (Array Int32) == .array .int4)
  assertTrue "PgType List ContactEmailWrapper" (AppFrame.Postgres.PgType.pgType (List ContactEmailWrapper) == .array .text)
  assertTrue "PgType List JsonOnlyItem fallback" (AppFrame.Postgres.PgType.pgType (List JsonOnlyItem) == .jsonb)
  assertEq "PgTypeKind.array toSql" (AppFrame.Postgres.PgTypeKind.array .text |>.toSql) "text[]"
  assertEq "PgTypeKind.numeric unconstrained" (AppFrame.Postgres.PgTypeKind.numeric none none |>.toSql) "numeric"
  assertEq "PgTypeKind.numeric precision" (AppFrame.Postgres.PgTypeKind.numeric (some 10) none |>.toSql) "numeric(10)"
  assertEq "PgTypeKind.numeric precision+scale" (AppFrame.Postgres.PgTypeKind.numeric (some 10) (some 2) |>.toSql) "numeric(10, 2)"
  assertEq "PgTypeKind.numeric negative scale" (AppFrame.Postgres.PgTypeKind.numeric (some 10) (some (-2)) |>.toSql) "numeric(10, -2)"

  let tags : List String := ["a", "b"]
  assertTrue "ToSqlValue List String" (AppFrame.Postgres.toSqlValue tags == .array #[.text "a", .text "b"])
  assertTrue "FromSqlValue List String" ((AppFrame.Postgres.fromSqlValue (.array #[.text "a", .text "b"]) |>.toOption) == some tags)
  assertTrue "ToSqlValue Array ContactEmailWrapper" (AppFrame.Postgres.toSqlValue #[wrappedEmail] == .array #[.text email.value])
  assertTrue "FromSqlValue Array ContactEmailWrapper" ((AppFrame.Postgres.fromSqlValue (.array #[.text email.value]) |>.toOption) == some #[wrappedEmail])
  let jsonItems : List JsonOnlyItem := [{ label := "x" }]
  assertTrue "ToSqlValue List JsonOnlyItem fallback" (AppFrame.Postgres.toSqlValue jsonItems == .jsonb (Lean.toJson jsonItems))
  assertTrue "FromSqlValue List JsonOnlyItem fallback" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson jsonItems)) |>.toOption) == some jsonItems)

@[test "`SqlRow` lookup by name and index, including NULL columns."]
public def testSqlRow : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let testRow : AppFrame.Postgres.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((testRow.get "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((testRow.get "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((testRow.getAt 0 |>.toOption) == some uuid)

@[test "Struct DB column."]
public def testStructDbColumn : IO Unit := do
  let addr : AddressJsonb := { street := "Main St 1", city := "Helsinki" }
  assertTrue "AddressJsonb PgType" (AppFrame.Postgres.PgType.pgType AddressJsonb == .jsonb)
  assertTrue "AddressJsonb ToSqlValue" (AppFrame.Postgres.toSqlValue addr == .jsonb (Lean.toJson addr))
  assertTrue "AddressJsonb FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson addr)) |>.toOption) == some addr)

  let sfn : SingleFieldNote := { note := ⟨"a@b.com"⟩ }
  assertTrue "SingleFieldNote PgType is jsonb" (AppFrame.Postgres.PgType.pgType SingleFieldNote == .jsonb)
  assertTrue "SingleFieldNote ToJson is object" (Lean.toJson sfn == Lean.Json.mkObj [("note", Lean.Json.str "a@b.com")])
  assertTrue "SingleFieldNote ToSqlValue is jsonb" (AppFrame.Postgres.toSqlValue sfn == .jsonb (Lean.toJson sfn))
  assertTrue "SingleFieldNote FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson sfn)) |>.toOption) == some sfn)
  assertTrue "SingleFieldNote Zod is object" (AppFrame.SDK.Zod.toZodString SingleFieldNote == "z.object({\n  note: z.email().brand<\"EmailAddress\">(),\n})")
  match AppFrame.Validation.validate ({ note := ⟨"bad"⟩ } : SingleFieldNote) with
  | .ok _ => throw <| IO.userError "FAIL [SingleFieldNote invalid]: expected error"
  | .errors errs =>
    assertTrue "SingleFieldNote validation field prefix" (errs.size == 1 && errs[0]!.field == some "note" && errs[0]!.code == "invalid_email")

  let cols := (AppFrame.Postgres.Table.schema (α := CustomerWithAddress)).columns
  assertTrue "CustomerWithAddress address col jsonb" (cols.any fun c => c.name == "address" && c.pgType == .jsonb)
  assertTrue "CustomerWithAddress note col jsonb" (cols.any fun c => c.name == "note" && c.pgType == .jsonb)

private structure FkTenantId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

private instance : AppFrame.Postgres.PgTenantKey FkTenantId where

private structure FkTenant where
  id : FkTenantId
  name : String
  deriving AppFrame.DbTable

private structure FkCategoryId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

private structure FkCategory where
  id : FkCategoryId
  tenantId : FkTenantId
  parentId : Option FkCategoryId := none
  externalRefId : Option FkCategoryId := none
  label : String

@[db_relation, expose]
private def fkCategoryTenantRel : AppFrame.Relations.Relation FkCategory FkTenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
private def fkCategoryParentRel : AppFrame.Relations.Relation FkCategory FkCategory :=
  { name := "parent"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "tenantId"), ("parentId", "id")]
    foreignKey := some { onDelete := .setNull, name := some "fk_cat_parent" } }

@[db_relation, expose]
private def fkCategoryChildrenRel : AppFrame.Relations.Relation FkCategory FkCategory :=
  fkCategoryParentRel.inverse (name := "children") (cardinality := .many)

deriving instance AppFrame.DbTable for FkCategory

private structure FkItemId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

private structure FkItem where
  id : FkItemId
  categoryId : FkCategoryId
  title : String

@[db_relation, expose]
private def fkItemCategoryRel : AppFrame.Relations.Relation FkItem FkCategory :=
  { name := "category"
    cardinality := .one
    joinColumns := [("categoryId", "id")]
    foreignKey := some { onDelete := .restrict, index := false } }

deriving instance AppFrame.DbTable for FkItem

@[test "Relation-driven foreign keys, onDelete, self-ref, inverse, and index deduplication."]
public def testRelationForeignKeys : IO Unit := do
  let catSchema := AppFrame.Postgres.Table.schema (α := FkCategory)
  assertEq "FkCategory fk count" catSchema.foreignKeys.length 2

  let tenantFk? := catSchema.foreignKeys.find? (·.refTable == "fk_tenants")
  assertTrue "FkCategory tenant FK"
    (tenantFk?.map (fun fk => (fk.columns, fk.refColumns, fk.onDelete)) ==
      some (["tenantId"], ["id"], .noAction))

  let parentFk? := catSchema.foreignKeys.find? (·.name == some "fk_cat_parent")
  assertTrue "FkCategory self-ref parent FK"
    (parentFk?.map (fun fk => (fk.columns, fk.refTable, fk.refColumns, fk.onDelete)) ==
      some (["tenantId", "parentId"], "fk_categories", ["tenantId", "id"], .setNull))

  -- `tenantId` index is skipped because `UNIQUE ("tenantId", "id")` already covers `tenantId` prefix;
  -- only the composite `("tenantId", "parentId")` index is emitted.
  assertEq "FkCategory index count" catSchema.indexes.length 1
  assertTrue "FkCategory composite parent index"
    (catSchema.indexes.any fun idx => idx.columns == ["tenantId", "parentId"])

  -- `externalRefId` has no FK relation and no DEFAULT uuidv7().
  let extCol? := catSchema.columns.find? (·.name == "externalRefId")
  assertTrue "externalRefId has no default" (extCol?.bind (·.defaultSql) == none)

  -- `Relation.inverse` swaps joinColumns and clears foreignKey.
  assertEq "fkCategoryChildrenRel joinColumns"
    fkCategoryChildrenRel.joinColumns [("tenantId", "tenantId"), ("id", "parentId")]
  assertTrue "fkCategoryChildrenRel has no foreignKey" fkCategoryChildrenRel.foreignKey.isNone

  let itemSchema := AppFrame.Postgres.Table.schema (α := FkItem)
  assertEq "FkItem fk count" itemSchema.foreignKeys.length 1
  assertTrue "FkItem category FK restrict"
    (itemSchema.foreignKeys.any fun fk =>
      fk.columns == ["categoryId"] &&
      fk.refTable == "fk_categories" &&
      fk.refColumns == ["id"] &&
      fk.onDelete == .restrict)
  assertEq "FkItem index := false" itemSchema.indexes.length 0

end AppFrameTests.Postgres
