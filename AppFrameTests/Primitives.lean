module

import Std.Data.HashSet
import AppFrame
import AppFrame.Postgres
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.Primitives

open AppFrameTests.Harness

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.DbColumn

private structure ContactModel where
  name : String
  primary : AppFrame.Primitives.EmailAddress
  secondary : Option AppFrame.Primitives.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving AppFrame.Payload

@[test "Values and equality."]
public def testValuesAndEquality : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let email : AppFrame.Primitives.EmailAddress := ⟨"billing@example.com"⟩
  let lang : AppFrame.Primitives.LanguageCode := ⟨"en"⟩
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := ⟨ts⟩
  let updatedAt : AppFrame.Primitives.UpdatedAt := ⟨ts⟩
  let deletedAt : AppFrame.Primitives.DeletedAt := {}
  let deletedAtSet : AppFrame.Primitives.DeletedAt := ⟨some ts⟩
  assertTrue "UuidV7" (uuid == ⟨"01950000-0000-7000-8000-000000000001"⟩)
  assertTrue "EmailAddress" (email.value == "billing@example.com")
  assertTrue "LanguageCode" (lang == ⟨"en"⟩)
  assertTrue "Version" (version == ⟨0⟩)
  assertTrue "timestamps" (
    createdAt == ⟨ts⟩ && updatedAt == ⟨ts⟩ &&
    deletedAt == ⟨none⟩ && deletedAtSet == ⟨some ts⟩)

@[test "JSON encoding and roundtrip."]
public def testJsonEncodingAndRoundtrip : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let email : AppFrame.Primitives.EmailAddress := ⟨"billing@example.com"⟩
  let lang : AppFrame.Primitives.LanguageCode := ⟨"en"⟩
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := ⟨ts⟩
  let updatedAt : AppFrame.Primitives.UpdatedAt := ⟨ts⟩
  let deletedAt : AppFrame.Primitives.DeletedAt := {}
  let deletedAtSet : AppFrame.Primitives.DeletedAt := ⟨some ts⟩
  assertTrue "transparent JSON encoding" (
    Lean.toJson uuid == Lean.Json.str "01950000-0000-7000-8000-000000000001" &&
    Lean.toJson version == Lean.toJson (0 : Int) &&
    Lean.toJson createdAt == Lean.Json.str "1970-01-01T00:00:00Z" &&
    Lean.toJson deletedAt == Lean.Json.null &&
    Lean.toJson deletedAtSet == Lean.Json.str "1970-01-01T00:00:00Z")
  let date := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 29
  assertJsonRoundtrip "UuidV7" uuid
  assertJsonRoundtrip "EmailAddress" email
  assertJsonRoundtrip "LanguageCode" lang
  assertJsonRoundtrip "Version" version
  assertJsonRoundtrip "CreatedAt" createdAt
  assertJsonRoundtrip "UpdatedAt" updatedAt
  assertJsonRoundtrip "DeletedAt (none)" deletedAt
  assertJsonRoundtrip "DeletedAt (some)" deletedAtSet
  assertJsonRoundtrip "Std.Time.PlainDate" date

@[test "To string and hashable."]
public def testToStringAndHashable : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let version : AppFrame.Primitives.Version := {}
  let validContact : ContactModel := {
    name := ""
    primary := ⟨"alice@example.com"⟩
    secondary := some ⟨"bob@example.com"⟩
    wrapped := ⟨⟨"wrap@example.com"⟩⟩
  }
  assertTrue "ToString UuidV7" (toString uuid == "01950000-0000-7000-8000-000000000001")
  assertTrue "ToString Version" (toString version == "0")
  assertTrue "ToString nested Transparent" (s!"{validContact.wrapped}" == "wrap@example.com")
  let uuidSet : Std.HashSet AppFrame.Primitives.UuidV7 := Std.HashSet.ofList [uuid, uuid]
  assertTrue "HashSet Transparent size" (uuidSet.size == 1 && uuidSet.contains uuid)
  let contactSet : Std.HashSet ContactModel := Std.HashSet.ofList [validContact, validContact]
  assertTrue "HashSet Payload size" (contactSet.size == 1 && contactSet.contains validContact)

@[test "Email, UUID, language-code, and timestamp validation."]
public def testPrimitiveValidation : IO Unit := do
  let uuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let email : AppFrame.Primitives.EmailAddress := ⟨"billing@example.com"⟩
  let lang : AppFrame.Primitives.LanguageCode := ⟨"en"⟩
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := ⟨ts⟩
  let updatedAt : AppFrame.Primitives.UpdatedAt := ⟨ts⟩
  let deletedAt : AppFrame.Primitives.DeletedAt := {}

  assertTrue "EmailAddress valid" ((AppFrame.Validation.validate email).isOk)
  assertTrue "EmailAddress.parse valid" ((AppFrame.Primitives.EmailAddress.parse "user+tag@sub.example.com").isOk)
  for badEmail in ["", "plainaddress", "@example.com", "user@", "user@domain", "user@.com", "user@a..b.com", "user name@example.com"] do
    match AppFrame.Primitives.EmailAddress.parse badEmail with
    | .ok _ => throw <| IO.userError s!"FAIL [EmailAddress invalid]: '{badEmail}' should fail"
    | .errors errs =>
      if errs.size != 1 || errs[0]!.code != "invalid_email" then
        throw <| IO.userError s!"FAIL [EmailAddress invalid error]: unexpected error for '{badEmail}'"

  assertTrue "UuidV7 valid" ((AppFrame.Validation.validate uuid).isOk)
  assertTrue "UuidV7 invalid" (!(AppFrame.Primitives.UuidV7.parse "not-a-uuid").isOk)
  assertTrue "UuidV7 rejects v4" (!(AppFrame.Primitives.UuidV7.parse "11111111-1111-4111-8111-111111111111").isOk)
  assertTrue "UuidV7 rejects nil" (!(AppFrame.Primitives.UuidV7.parse "00000000-0000-0000-0000-000000000000").isOk)
  assertTrue "LanguageCode valid" ((AppFrame.Validation.validate lang).isOk)
  assertTrue "LanguageCode FI valid" ((AppFrame.Primitives.LanguageCode.parse "FI").isOk)
  assertTrue "LanguageCode invalid" (!(AppFrame.Primitives.LanguageCode.parse "eng").isOk)
  assertTrue "LanguageCode digits invalid" (!(AppFrame.Primitives.LanguageCode.parse "1a").isOk)
  assertTrue "LanguageCode empty invalid" (!(AppFrame.Primitives.LanguageCode.parse "").isOk)
  assertTrue "Version valid" ((AppFrame.Validation.validate version).isOk)
  assertTrue "Version negative" (!(AppFrame.Validation.validate (⟨-1⟩ : AppFrame.Primitives.Version)).isOk)
  assertTrue "CreatedAt valid" ((AppFrame.Validation.validate createdAt).isOk)
  assertTrue "UpdatedAt valid" ((AppFrame.Validation.validate updatedAt).isOk)
  assertTrue "DeletedAt valid" ((AppFrame.Validation.validate deletedAt).isOk)

@[test "Decimal string/JSON roundtrip and SQL numeric mapping."]
public def testDecimal : IO Unit := do
  let price : AppFrame.Primitives.Decimal 10 2 := ⟨"19.99"⟩
  assertEq "Decimal ToString" (toString price) "19.99"
  assertJsonRoundtrip "Decimal 10 2" price
  assertEq "Decimal Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := AppFrame.Primitives.Decimal 10 2)).toOption.map (·.ddlType)) (some "numeric(10, 2)")
  assertTrue "Decimal Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) price).toOption == some (.decimal "19.99"))
  assertTrue "Decimal Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := AppFrame.Primitives.Decimal 10 2) (.decimal "19.99") |>.toOption) == some price)

  assertTrue "Decimal valid" ((AppFrame.Validation.validate price).isOk)
  assertTrue "Decimal negative valid" ((AppFrame.Primitives.Decimal.parse (p := 10) (s := 2) "-99999999.99").isOk)
  assertTrue "Decimal int valid" ((AppFrame.Primitives.Decimal.parse (p := 10) (s := 2) "42").isOk)
  assertTrue "Decimal too many int digits" (!(AppFrame.Primitives.Decimal.parse (p := 10) (s := 2) "100000000.00").isOk)
  assertTrue "Decimal too many frac digits" (!(AppFrame.Primitives.Decimal.parse (p := 10) (s := 2) "1.234").isOk)
  assertTrue "Decimal non-numeric" (!(AppFrame.Primitives.Decimal.parse (p := 10) (s := 2) "12.ab").isOk)
  assertTrue "Decimal badScale invalid" (!(AppFrame.Validation.validate (⟨"1"⟩ : AppFrame.Primitives.Decimal 2 3)).isOk)
  assertTrue "Decimal Schema" (((AppFrame.SDK.Zod.render (AppFrame.Schema.Schema.schema (α := AppFrame.Primitives.Decimal 10 2))).splitOn "Decimal_10_2").length > 1)

end AppFrameTests.Primitives
