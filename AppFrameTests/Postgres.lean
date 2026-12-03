module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Postgres

open AppFrameTests.Harness

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Primitive

private structure JsonOnlyItem where
  label : String
  deriving Lean.ToJson, Lean.FromJson, BEq

private def testToAndFromSqlValue : IO Unit := do
  let uuid : AppFrame.Primitives.Uuid := ⟨"01950000-0000-7000-8000-000000000001"⟩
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
  assertTrue "FromSqlValue PgTypes.Int2" ((AppFrame.Postgres.fromSqlValue (.int16 7) |>.toOption) == some (⟨7⟩ : AppFrame.Postgres.PgTypes.Int2))
  assertTrue "FromSqlValue PgTypes.Decimal" ((AppFrame.Postgres.fromSqlValue (.decimal "12.34") |>.toOption) == some (⟨"12.34"⟩ : AppFrame.Postgres.PgTypes.Decimal))
  assertTrue "ToSqlValue PgTypes.Bytea" (AppFrame.Postgres.toSqlValue (⟨ByteArray.mk #[1, 2, 3]⟩ : AppFrame.Postgres.PgTypes.Bytea) == .bytea (ByteArray.mk #[1, 2, 3]))
  assertTrue "FromSqlValue PgTypes.Bytea" ((AppFrame.Postgres.fromSqlValue (.bytea (ByteArray.mk #[1, 2, 3])) |>.toOption) == some (⟨ByteArray.mk #[1, 2, 3]⟩ : AppFrame.Postgres.PgTypes.Bytea))

  assertTrue "PgType List String" (AppFrame.Postgres.PgType.pgType (List String) == .array .text)
  assertTrue "PgType Array Int32" (AppFrame.Postgres.PgType.pgType (Array Int32) == .array .int4)
  assertTrue "PgType List ContactEmailWrapper" (AppFrame.Postgres.PgType.pgType (List ContactEmailWrapper) == .array .text)
  assertTrue "PgType List JsonOnlyItem fallback" (AppFrame.Postgres.PgType.pgType (List JsonOnlyItem) == .jsonb)
  assertEq "PgTypeKind.array toSql" (AppFrame.Postgres.PgTypeKind.array .text |>.toSql) "text[]"

  let tags : List String := ["a", "b"]
  assertTrue "ToSqlValue List String" (AppFrame.Postgres.toSqlValue tags == .array #[.text "a", .text "b"])
  assertTrue "FromSqlValue List String" ((AppFrame.Postgres.fromSqlValue (.array #[.text "a", .text "b"]) |>.toOption) == some tags)
  assertTrue "ToSqlValue Array ContactEmailWrapper" (AppFrame.Postgres.toSqlValue #[wrappedEmail] == .array #[.text email.value])
  assertTrue "FromSqlValue Array ContactEmailWrapper" ((AppFrame.Postgres.fromSqlValue (.array #[.text email.value]) |>.toOption) == some #[wrappedEmail])
  let jsonItems : List JsonOnlyItem := [{ label := "x" }]
  assertTrue "ToSqlValue List JsonOnlyItem fallback" (AppFrame.Postgres.toSqlValue jsonItems == .jsonb (Lean.toJson jsonItems))
  assertTrue "FromSqlValue List JsonOnlyItem fallback" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson jsonItems)) |>.toOption) == some jsonItems)

private def testSqlRow : IO Unit := do
  let uuid : AppFrame.Primitives.Uuid := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let testRow : AppFrame.Postgres.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((testRow.get "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((testRow.get "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((testRow.getAt 0 |>.toOption) == some uuid)

public def suite : TestSuite := {
  name := "AppFrame.Postgres"
  cases := [
    { name := "toAndFromSqlValue", run := testToAndFromSqlValue },
    { name := "sqlRow", run := testSqlRow }
  ]
}

end AppFrameTests.Postgres
