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

  assertTrue "Postgres encode Uuid" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) uuid).toOption == some (.uuid uuid.value))
  assertTrue "Postgres encode EmailAddress" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) email).toOption == some (.text email.value))
  assertTrue "Postgres encode Version" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) version).toOption == some (.int64 0))
  assertTrue "Postgres encode CreatedAt" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) createdAt).toOption == some (.timestamp "1970-01-01T00:00:00Z"))
  assertTrue "Postgres encode DeletedAt none" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) deletedAt).toOption == some .null)
  assertTrue "Postgres encode DeletedAt some" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) deletedAtSet).toOption == some (.timestamp "1970-01-01T00:00:00Z"))
  assertTrue "Postgres encode derived Primitive" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) wrappedEmail).toOption == some (.text email.value))

  assertTrue "Postgres decode Uuid" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.UuidV7) (.uuid uuid.value) |>.toOption) == some uuid)
  assertTrue "Postgres decode EmailAddress" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.EmailAddress) (.text email.value) |>.toOption) == some email)
  assertTrue "Postgres decode Version" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.Version) (.int64 3) |>.toOption) == some (⟨3⟩ : AppFrame.Primitives.Version))
  assertTrue "Postgres decode CreatedAt" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.CreatedAt) (.timestamp "1970-01-01T00:00:00Z") |>.toOption) == some createdAt)
  assertTrue "Postgres decode DeletedAt null" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.DeletedAt) .null |>.toOption) == some deletedAt)
  assertTrue "Postgres decode DeletedAt some" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.DeletedAt) (.timestamp "1970-01-01T00:00:00Z") |>.toOption) == some deletedAtSet)
  assertTrue "Postgres decode derived Primitive" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := ContactEmailWrapper) (.text email.value) |>.toOption) == some wrappedEmail)

  assertTrue "Postgres storage List String" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := List String)).toOption.map (·.ddlType) == some "text[]")
  assertTrue "Postgres storage Array Int32" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := Array Int32)).toOption.map (·.ddlType) == some "int4[]")
  assertTrue "Postgres storage List ContactEmailWrapper" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := List ContactEmailWrapper)).toOption.map (·.ddlType) == some "text[]")
  assertTrue "Postgres storage List JsonOnlyItem fallback" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := List JsonOnlyItem)).toOption.map (·.ddlType) == some "jsonb")
  assertEq "Postgres.storageSql array" (AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := Array String) |>.toOption.map (·.ddlType)) (some "text[]")
  assertEq "Postgres.storageSql numeric precision+scale" (AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := AppFrame.Primitives.Decimal 10 2) |>.toOption.map (·.ddlType)) (some "numeric(10, 2)")
  assertEq "Postgres.storageSql json" (AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := Lean.Json) |>.toOption.map (·.ddlType)) (some "jsonb")
  assertEq "Postgres.storageSql bytes" (AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := ByteArray) |>.toOption.map (·.ddlType)) (some "bytea")

  let tags : List String := ["a", "b"]
  assertTrue "Postgres encode List String" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) tags).toOption == some (.array #[.text "a", .text "b"] (some "text")))
  assertTrue "Postgres decode List String" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := List String) (.array #[.text "a", .text "b"] (some "text")) |>.toOption) == some tags)
  assertTrue "Postgres encode Array ContactEmailWrapper" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) #[wrappedEmail]).toOption == some (.array #[.text email.value] (some "text")))
  assertTrue "Postgres decode Array ContactEmailWrapper" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := Array ContactEmailWrapper) (.array #[.text email.value] (some "text")) |>.toOption) == some #[wrappedEmail])
  let jsonItems : List JsonOnlyItem := [{ label := "x" }]
  assertTrue "Postgres encode List JsonOnlyItem fallback" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) jsonItems).toOption == some (.json (Lean.toJson jsonItems)))
  assertTrue "Postgres decode List JsonOnlyItem fallback" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := List JsonOnlyItem) (.json (Lean.toJson jsonItems)) |>.toOption) == some jsonItems)

@[test "`SqlRow` lookup by name and index, including NULL columns."]
public def testSqlRow : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let testRow : AppFrame.Sql.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((AppFrame.Sql.SqlRow.get .postgres testRow "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((AppFrame.Sql.SqlRow.get .postgres testRow "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((AppFrame.Sql.SqlRow.getAt .postgres testRow 0 |>.toOption) == some uuid)

@[test "Struct DB column."]
public def testStructDbColumn : IO Unit := do
  let addr : AddressJsonb := { street := "Main St 1", city := "Helsinki" }
  assertTrue "AddressJsonb Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := AddressJsonb)).toOption.map (·.ddlType) == some "jsonb")
  assertTrue "AddressJsonb Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) addr).toOption == some (.json (Lean.toJson addr)))
  assertTrue "AddressJsonb Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AddressJsonb) (.json (Lean.toJson addr)) |>.toOption) == some addr)

  let sfn : SingleFieldNote := { note := ⟨"a@b.com"⟩ }
  assertTrue "SingleFieldNote Postgres storage is json" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := SingleFieldNote)).toOption.map (·.ddlType) == some "jsonb")
  assertTrue "SingleFieldNote ToJson is object" (Lean.toJson sfn == Lean.Json.mkObj [("note", Lean.Json.str "a@b.com")])
  assertTrue "SingleFieldNote Postgres encode is json" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) sfn).toOption == some (.json (Lean.toJson sfn)))
  assertTrue "SingleFieldNote Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := SingleFieldNote) (.json (Lean.toJson sfn)) |>.toOption) == some sfn)
  assertTrue "SingleFieldNote Zod is object" (AppFrame.SDK.Zod.toZodString SingleFieldNote == "z.object({\n  note: z.email().brand<\"EmailAddress\">(),\n})")
  match AppFrame.Validation.validate ({ note := ⟨"bad"⟩ } : SingleFieldNote) with
  | .ok _ => throw <| IO.userError "FAIL [SingleFieldNote invalid]: expected error"
  | .errors errs =>
    assertTrue "SingleFieldNote validation field prefix" (errs.size == 1 && errs[0]!.field == some "note" && errs[0]!.code == "invalid_email")

  let cols := (AppFrame.Sql.Table.schema (b := .postgres) (α := CustomerWithAddress)).columns
  assertTrue "CustomerWithAddress address col json" (cols.any fun c => c.name == "address" && c.storage.toOption.map (·.ddlType) == some "jsonb")
  assertTrue "CustomerWithAddress note col json" (cols.any fun c => c.name == "note" && c.storage.toOption.map (·.ddlType) == some "jsonb")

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
  let catSchema := AppFrame.Sql.Table.schema (b := .postgres) (α := FkCategory)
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

  let itemSchema := AppFrame.Sql.Table.schema (b := .postgres) (α := FkItem)
  assertEq "FkItem fk count" itemSchema.foreignKeys.length 1
  assertTrue "FkItem category FK restrict"
    (itemSchema.foreignKeys.any fun fk =>
      fk.columns == ["categoryId"] &&
      fk.refTable == "fk_categories" &&
      fk.refColumns == ["id"] &&
      fk.onDelete == .restrict)
  assertEq "FkItem index := false" itemSchema.indexes.length 0

end AppFrameTests.Postgres
