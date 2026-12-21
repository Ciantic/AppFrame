module

import AppFrame
import AppFrame.Postgres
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
  deriving AppFrame.Payload, AppFrame.Sql.Column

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

  assertTrue "ToSqlValue Uuid" (AppFrame.Sql.toSqlValue uuid == .uuid uuid.value)
  assertTrue "ToSqlValue EmailAddress" (AppFrame.Sql.toSqlValue email == .text email.value)
  assertTrue "ToSqlValue Version" (AppFrame.Sql.toSqlValue version == .int64 0)
  assertTrue "ToSqlValue CreatedAt" (AppFrame.Sql.toSqlValue createdAt == .timestamp "1970-01-01T00:00:00Z")
  assertTrue "ToSqlValue DeletedAt none" (AppFrame.Sql.toSqlValue deletedAt == .null)
  assertTrue "ToSqlValue DeletedAt some" (AppFrame.Sql.toSqlValue deletedAtSet == .timestamp "1970-01-01T00:00:00Z")
  assertTrue "ToSqlValue derived Primitive" (AppFrame.Sql.toSqlValue wrappedEmail == .text email.value)

  assertTrue "FromSqlValue Uuid" ((AppFrame.Sql.fromSqlValue (.uuid uuid.value) |>.toOption) == some uuid)
  assertTrue "FromSqlValue EmailAddress" ((AppFrame.Sql.fromSqlValue (.text email.value) |>.toOption) == some email)
  assertTrue "FromSqlValue Version" ((AppFrame.Sql.fromSqlValue (.int64 3) |>.toOption) == some (⟨3⟩ : AppFrame.Primitives.Version))
  assertTrue "FromSqlValue CreatedAt" ((AppFrame.Sql.fromSqlValue (.timestamp "1970-01-01T00:00:00Z") |>.toOption) == some createdAt)
  assertTrue "FromSqlValue DeletedAt null" ((AppFrame.Sql.fromSqlValue .null |>.toOption) == some deletedAt)
  assertTrue "FromSqlValue DeletedAt some" ((AppFrame.Sql.fromSqlValue (.timestamp "1970-01-01T00:00:00Z") |>.toOption) == some deletedAtSet)
  assertTrue "FromSqlValue derived Primitive" ((AppFrame.Sql.fromSqlValue (.text email.value) |>.toOption) == some wrappedEmail)

  assertTrue "SqlType List String" (AppFrame.Sql.SqlType.sqlType (List String) == .array .text)
  assertTrue "SqlType Array Int32" (AppFrame.Sql.SqlType.sqlType (Array Int32) == .array .int32)
  assertTrue "SqlType List ContactEmailWrapper" (AppFrame.Sql.SqlType.sqlType (List ContactEmailWrapper) == .array .text)
  assertTrue "SqlType List JsonOnlyItem fallback" (AppFrame.Sql.SqlType.sqlType (List JsonOnlyItem) == .json)
  assertEq "Postgres.Codec.pgTypeSql array" (AppFrame.Postgres.pgTypeSql (.array .text)) "text[]"
  assertEq "Postgres.Codec.pgTypeSql numeric unconstrained" (AppFrame.Postgres.pgTypeSql (.decimal none none)) "numeric"
  assertEq "Postgres.Codec.pgTypeSql numeric precision" (AppFrame.Postgres.pgTypeSql (.decimal (some 10) none)) "numeric(10)"
  assertEq "Postgres.Codec.pgTypeSql numeric precision+scale" (AppFrame.Postgres.pgTypeSql (.decimal (some 10) (some 2))) "numeric(10, 2)"
  assertEq "Postgres.Codec.pgTypeSql numeric negative scale" (AppFrame.Postgres.pgTypeSql (.decimal (some 10) (some (-2)))) "numeric(10, -2)"
  assertEq "Postgres.Codec.pgTypeSql json" (AppFrame.Postgres.pgTypeSql .json) "jsonb"
  assertEq "Postgres.Codec.pgTypeSql bytes" (AppFrame.Postgres.pgTypeSql .bytes) "bytea"

  let tags : List String := ["a", "b"]
  assertTrue "ToSqlValue List String" (AppFrame.Sql.toSqlValue tags == .array #[.text "a", .text "b"])
  assertTrue "FromSqlValue List String" ((AppFrame.Sql.fromSqlValue (.array #[.text "a", .text "b"]) |>.toOption) == some tags)
  assertTrue "ToSqlValue Array ContactEmailWrapper" (AppFrame.Sql.toSqlValue #[wrappedEmail] == .array #[.text email.value])
  assertTrue "FromSqlValue Array ContactEmailWrapper" ((AppFrame.Sql.fromSqlValue (.array #[.text email.value]) |>.toOption) == some #[wrappedEmail])
  let jsonItems : List JsonOnlyItem := [{ label := "x" }]
  assertTrue "ToSqlValue List JsonOnlyItem fallback" (AppFrame.Sql.toSqlValue jsonItems == .json (Lean.toJson jsonItems))
  assertTrue "FromSqlValue List JsonOnlyItem fallback" ((AppFrame.Sql.fromSqlValue (.json (Lean.toJson jsonItems)) |>.toOption) == some jsonItems)

@[test "`SqlRow` lookup by name and index, including NULL columns."]
public def testSqlRow : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let testRow : AppFrame.Sql.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((testRow.get "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((testRow.get "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((testRow.getAt 0 |>.toOption) == some uuid)

@[test "Struct DB column."]
public def testStructDbColumn : IO Unit := do
  let addr : AddressJsonb := { street := "Main St 1", city := "Helsinki" }
  assertTrue "AddressJsonb SqlType" (AppFrame.Sql.SqlType.sqlType AddressJsonb == .json)
  assertTrue "AddressJsonb ToSqlValue" (AppFrame.Sql.toSqlValue addr == .json (Lean.toJson addr))
  assertTrue "AddressJsonb FromSqlValue" ((AppFrame.Sql.fromSqlValue (.json (Lean.toJson addr)) |>.toOption) == some addr)

  let sfn : SingleFieldNote := { note := ⟨"a@b.com"⟩ }
  assertTrue "SingleFieldNote SqlType is json" (AppFrame.Sql.SqlType.sqlType SingleFieldNote == .json)
  assertTrue "SingleFieldNote ToJson is object" (Lean.toJson sfn == Lean.Json.mkObj [("note", Lean.Json.str "a@b.com")])
  assertTrue "SingleFieldNote ToSqlValue is json" (AppFrame.Sql.toSqlValue sfn == .json (Lean.toJson sfn))
  assertTrue "SingleFieldNote FromSqlValue" ((AppFrame.Sql.fromSqlValue (.json (Lean.toJson sfn)) |>.toOption) == some sfn)
  assertTrue "SingleFieldNote Zod is object" (AppFrame.SDK.Zod.toZodString SingleFieldNote == "z.object({\n  note: z.email().brand<\"EmailAddress\">(),\n})")
  match AppFrame.Validation.validate ({ note := ⟨"bad"⟩ } : SingleFieldNote) with
  | .ok _ => throw <| IO.userError "FAIL [SingleFieldNote invalid]: expected error"
  | .errors errs =>
    assertTrue "SingleFieldNote validation field prefix" (errs.size == 1 && errs[0]!.field == some "note" && errs[0]!.code == "invalid_email")

  let cols := (AppFrame.Sql.Table.schema (α := CustomerWithAddress)).columns
  assertTrue "CustomerWithAddress address col json" (cols.any fun c => c.name == "address" && c.sqlType == .json)
  assertTrue "CustomerWithAddress note col json" (cols.any fun c => c.name == "note" && c.sqlType == .json)

private structure FkTenantId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

private structure FkTenant where
  id : FkTenantId
  name : String
  deriving AppFrame.DbTable

private structure FkCategoryId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

@[db_write_guard (tenantId)]
private structure FkCategory where
  id : FkCategoryId
  tenantId : FkTenantId
  parentId : Option FkCategoryId := none
  externalRefId : Option FkCategoryId := none
  label : String

@[db_relation]
private def fkCategoryTenantRel : AppFrame.Relations.Relation FkCategory FkTenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation]
private def fkCategoryParentRel : AppFrame.Relations.Relation FkCategory FkCategory :=
  { name := "parent"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "tenantId"), ("parentId", "id")]
    foreignKey := some { onDelete := .setNull, name := some "fk_cat_parent" } }

@[db_relation]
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

@[db_relation]
private def fkItemCategoryRel : AppFrame.Relations.Relation FkItem FkCategory :=
  { name := "category"
    cardinality := .one
    joinColumns := [("categoryId", "id")]
    foreignKey := some { onDelete := .restrict, index := false } }

deriving instance AppFrame.DbTable for FkItem

@[test "Relation-driven foreign keys, onDelete, self-ref, inverse, and index deduplication."]
public def testRelationForeignKeys : IO Unit := do
  let catSchema := AppFrame.Sql.Table.schema (α := FkCategory)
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
  assertTrue "externalRefId has no default" (extCol?.bind (·.defaultSpec) == none)

  -- `Relation.inverse` swaps joinColumns and clears foreignKey.
  assertEq "fkCategoryChildrenRel joinColumns"
    fkCategoryChildrenRel.joinColumns [("tenantId", "tenantId"), ("id", "parentId")]
  assertTrue "fkCategoryChildrenRel has no foreignKey" fkCategoryChildrenRel.foreignKey.isNone

  let itemSchema := AppFrame.Sql.Table.schema (α := FkItem)
  assertEq "FkItem fk count" itemSchema.foreignKeys.length 1
  assertTrue "FkItem category FK restrict"
    (itemSchema.foreignKeys.any fun fk =>
      fk.columns == ["categoryId"] &&
      fk.refTable == "fk_categories" &&
      fk.refColumns == ["id"] &&
      fk.onDelete == .restrict)
  assertEq "FkItem index := false" itemSchema.indexes.length 0

end AppFrameTests.Postgres
