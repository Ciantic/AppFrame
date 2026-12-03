module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Postgres

open AppFrameTests.Harness

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Primitive

private def testSqlParamAndFromSqlValue : IO Unit := do
  let uuid : AppFrame.Primitives.Uuid := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let email : AppFrame.Primitives.EmailAddress := ⟨"billing@example.com"⟩
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := ⟨ts⟩
  let deletedAt : AppFrame.Primitives.DeletedAt := {}
  let deletedAtSet : AppFrame.Primitives.DeletedAt := ⟨some ts⟩
  let wrappedEmail : ContactEmailWrapper := ⟨email⟩

  assertTrue "ToSqlParam Uuid" (AppFrame.Postgres.toSqlParam uuid == .uuid uuid.value)
  assertTrue "ToSqlParam EmailAddress" (AppFrame.Postgres.toSqlParam email == .text email.value)
  assertTrue "ToSqlParam Version" (AppFrame.Postgres.toSqlParam version == .int64 0)
  assertTrue "ToSqlParam CreatedAt" (AppFrame.Postgres.toSqlParam createdAt == .timestamptz "1970-01-01T00:00:00Z")
  assertTrue "ToSqlParam DeletedAt none" (AppFrame.Postgres.toSqlParam deletedAt == .null)
  assertTrue "ToSqlParam DeletedAt some" (AppFrame.Postgres.toSqlParam deletedAtSet == .timestamptz "1970-01-01T00:00:00Z")
  assertTrue "ToSqlParam derived Primitive" (AppFrame.Postgres.toSqlParam wrappedEmail == .text email.value)

  assertTrue "FromSqlValue Uuid" ((AppFrame.Postgres.fromSqlValue (.uuid uuid.value) |>.toOption) == some uuid)
  assertTrue "FromSqlValue EmailAddress" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some email)
  assertTrue "FromSqlValue Version" ((AppFrame.Postgres.fromSqlValue (.int64 3) |>.toOption) == some (⟨3⟩ : AppFrame.Primitives.Version))
  assertTrue "FromSqlValue CreatedAt" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some createdAt)
  assertTrue "FromSqlValue DeletedAt null" ((AppFrame.Postgres.fromSqlValue .null |>.toOption) == some deletedAt)
  assertTrue "FromSqlValue DeletedAt some" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some deletedAtSet)
  assertTrue "FromSqlValue derived Primitive" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some wrappedEmail)
  assertTrue "FromSqlValue PgTypes.Int2" ((AppFrame.Postgres.fromSqlValue (.int16 7) |>.toOption) == some (⟨7⟩ : AppFrame.Postgres.PgTypes.Int2))
  assertTrue "FromSqlValue PgTypes.Decimal" ((AppFrame.Postgres.fromSqlValue (.decimal "12.34") |>.toOption) == some (⟨"12.34"⟩ : AppFrame.Postgres.PgTypes.Decimal))
  assertTrue "ToSqlParam PgTypes.Bytea" (AppFrame.Postgres.toSqlParam (⟨ByteArray.mk #[1, 2, 3]⟩ : AppFrame.Postgres.PgTypes.Bytea) == .bytea (ByteArray.mk #[1, 2, 3]))
  assertTrue "FromSqlValue PgTypes.Bytea" ((AppFrame.Postgres.fromSqlValue (.bytea (ByteArray.mk #[1, 2, 3])) |>.toOption) == some (⟨ByteArray.mk #[1, 2, 3]⟩ : AppFrame.Postgres.PgTypes.Bytea))

private def testSqlRow : IO Unit := do
  let uuid : AppFrame.Primitives.Uuid := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let testRow : AppFrame.Postgres.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((testRow.get "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((testRow.get "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((testRow.getAt 0 |>.toOption) == some uuid)

public def suite : TestSuite := {
  name := "AppFrame.Postgres"
  cases := [
    { name := "sqlParamAndFromSqlValue", run := testSqlParamAndFromSqlValue },
    { name := "sqlRow", run := testSqlRow }
  ]
}

end AppFrameTests.Postgres
