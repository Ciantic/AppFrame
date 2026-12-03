module

import Std.Data.HashSet
import AppFrame

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Primitive

private structure ContactModel where
  name : String
  primary : AppFrame.Primitives.EmailAddress
  secondary : Option AppFrame.Primitives.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving AppFrame.Model

private structure DateRangeModel where
  email : AppFrame.Primitives.EmailAddress
  startDay : Nat
  endDay : Nat
  deriving AppFrame.Model

private structure BigNat where
  value : Nat
  deriving Repr, BEq

private instance : Lean.ToJson BigNat where
  toJson b := AppFrame.Json.natAsStringToJson b.value

private instance : Lean.FromJson BigNat where
  fromJson? j := BigNat.mk <$> AppFrame.Json.natAsStringFromJson? j

private instance : AppFrame.Validation.Validatable BigNat where
  validate := pure

private instance : AppFrame.Zod.ZodSchema BigNat where
  schema := AppFrame.Zod.ZodExpr.natAsBigInt |>.branded "BigNat"

private structure BigNatModel where
  label : String
  amount : BigNat
  deriving AppFrame.Model

private inductive InvoiceStatus where
  | draft
  | sent
  | paid
  deriving AppFrame.Zod.ZodSchema

private instance : AppFrame.Validation.Validatable DateRangeModel where
  validate x :=
    (fun valid _ => valid)
      <$> AppFrame.Validation.validateFields x
      <*> AppFrame.Validation.field "endDay"
            (AppFrame.Validation.check (x.startDay <= x.endDay)
              "invalid_range" "endDay must be >= startDay" x)

private def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match x |> Lean.toJson |> Lean.fromJson? with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

public def main : IO Unit := do
  let uuid : AppFrame.Primitives.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
  let email : AppFrame.Primitives.EmailAddress := { value := "billing@example.com" }
  let lang : AppFrame.Primitives.LanguageCode := { value := "en" }
  let version : AppFrame.Primitives.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Primitives.CreatedAt := { value := ts }
  let updatedAt : AppFrame.Primitives.UpdatedAt := { value := ts }
  let deletedAt : AppFrame.Primitives.DeletedAt := {}
  let deletedAtSet : AppFrame.Primitives.DeletedAt := { value := some ts }
  if uuid != { value := "01950000-0000-7000-8000-000000000001" } then
    throw <| IO.userError "FAIL [AppFrame.Primitives.Uuid]"
  if email != { value := "billing@example.com" } then
    throw <| IO.userError "FAIL [AppFrame.Primitives.EmailAddress]"
  if lang != { value := "en" } then
    throw <| IO.userError "FAIL [AppFrame.Primitives.LanguageCode]"
  if version != { value := 0 } then
    throw <| IO.userError "FAIL [AppFrame.Primitives.Version]"
  if createdAt != { value := ts } || updatedAt != { value := ts } ||
     deletedAt != { value := none } || deletedAtSet != { value := some ts } then
    throw <| IO.userError "FAIL [AppFrame timestamps]"
  if Lean.toJson uuid != Lean.Json.str "01950000-0000-7000-8000-000000000001" ||
     Lean.toJson version != Lean.toJson (0 : Int) ||
     Lean.toJson createdAt != Lean.Json.str "1970-01-01T00:00:00Z" ||
     Lean.toJson deletedAt != Lean.Json.null ||
     Lean.toJson deletedAtSet != Lean.Json.str "1970-01-01T00:00:00Z" then
    throw <| IO.userError "FAIL [AppFrame transparent JSON encoding]"
  let date := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 29
  assertJsonRoundtrip "AppFrame.Primitives.Uuid" uuid
  assertJsonRoundtrip "AppFrame.Primitives.EmailAddress" email
  assertJsonRoundtrip "AppFrame.Primitives.LanguageCode" lang
  assertJsonRoundtrip "AppFrame.Primitives.Version" version
  assertJsonRoundtrip "AppFrame.Primitives.CreatedAt" createdAt
  assertJsonRoundtrip "AppFrame.Primitives.UpdatedAt" updatedAt
  assertJsonRoundtrip "AppFrame.Primitives.DeletedAt (none)" deletedAt
  assertJsonRoundtrip "AppFrame.Primitives.DeletedAt (some)" deletedAtSet
  assertJsonRoundtrip "Std.Time.PlainDate" date

  -- AppFrame.Validation combinators & applicative accumulation
  let assertTrue (label : String) (cond : Bool) : IO Unit := do
    if !cond then
      throw <| IO.userError s!"FAIL [{label}]"

  let bad :=
    Prod.mk
      <$> AppFrame.Validation.field "name" (AppFrame.Validation.nonEmpty "")
      <*> AppFrame.Validation.field "tag" (AppFrame.Validation.minLength 3 "ab")
  match bad with
  | .ok _ => throw <| IO.userError "FAIL [Validate applicative]: expected errors"
  | .errors errs =>
    assertTrue "Validate error count" (errs.size == 2)
    assertTrue "Validate first field" (errs[0]!.field == some "name" && errs[0]!.code == "required")
    assertTrue "Validate second field" (errs[1]!.field == some "tag" && errs[1]!.code == "min_length")

  let good :=
    Prod.mk
      <$> AppFrame.Validation.field "name" (AppFrame.Validation.nonEmpty "Acme")
      <*> AppFrame.Validation.field "tag" (AppFrame.Validation.minLength 3 "abc")
  assertTrue "Validate success" (good == .ok ("Acme", "abc"))

  let nested := (AppFrame.Validation.field "city" (AppFrame.Validation.nonEmpty "")).withField "address"
  match nested with
  | .ok _ => throw <| IO.userError "FAIL [nested field]: expected error"
  | .errors errs =>
    assertTrue "nested field path" (errs.size == 1 && errs[0]!.field == some "address.city")

  assertTrue "optional none" (AppFrame.Validation.optional AppFrame.Validation.nonEmpty none == .ok none)
  assertTrue "optional some ok" (AppFrame.Validation.optional AppFrame.Validation.nonEmpty (some "hi") == .ok (some "hi"))
  assertTrue "optional some err" (!(AppFrame.Validation.optional AppFrame.Validation.nonEmpty (some "")).isOk)

  let itemsErr := AppFrame.Validation.each AppFrame.Validation.nonEmpty #["ok", "", "also-ok", ""]
  match itemsErr with
  | .ok _ => throw <| IO.userError "FAIL [each]: expected errors"
  | .errors errs =>
    assertTrue "each error count" (errs.size == 2)
    assertTrue "each index 1" (errs[0]!.field == some "[1]")
    assertTrue "each index 3" (errs[1]!.field == some "[3]")

  -- EmailAddress validation
  if !(AppFrame.Validation.validate email).isOk then
    throw <| IO.userError "FAIL [EmailAddress valid]"
  if !(AppFrame.Primitives.EmailAddress.parse "user+tag@sub.example.com").isOk then
    throw <| IO.userError "FAIL [EmailAddress.parse valid]"
  for badEmail in ["", "plainaddress", "@example.com", "user@", "user@domain", "user@.com", "user@a..b.com", "user name@example.com"] do
    match AppFrame.Primitives.EmailAddress.parse badEmail with
    | .ok _ => throw <| IO.userError s!"FAIL [EmailAddress invalid]: '{badEmail}' should fail"
    | .errors errs =>
      if errs.size != 1 || errs[0]!.code != "invalid_email" then
        throw <| IO.userError s!"FAIL [EmailAddress invalid error]: unexpected error for '{badEmail}'"

  -- Derived Validatable on Model and Primitive wrapper
  let validContact : ContactModel := {
    name := ""
    primary := { value := "alice@example.com" }
    secondary := some { value := "bob@example.com" }
    wrapped := { value := { value := "wrap@example.com" } }
  }
  assertTrue "ContactModel valid" ((AppFrame.Validation.validate validContact).isOk)

  let invalidContact : ContactModel := {
    name := ""
    primary := { value := "bad-email" }
    secondary := some { value := "also-bad" }
    wrapped := { value := { value := "nope" } }
  }
  match AppFrame.Validation.validate invalidContact with
  | .ok _ => throw <| IO.userError "FAIL [ContactModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactModel error count" (errs.size == 3)
    assertTrue "ContactModel primary field" (errs[0]!.field == some "primary" && errs[0]!.code == "invalid_email")
    assertTrue "ContactModel secondary field" (errs[1]!.field == some "secondary" && errs[1]!.code == "invalid_email")
    assertTrue "ContactModel wrapped field" (errs[2]!.field == some "wrapped" && errs[2]!.code == "invalid_email")

  -- Cross-field Validatable override composing validateFields
  let validRange : DateRangeModel := { email := { value := "ok@example.com" }, startDay := 1, endDay := 5 }
  assertTrue "DateRangeModel valid" ((AppFrame.Validation.validate validRange).isOk)

  let invalidRange : DateRangeModel := { email := { value := "bad" }, startDay := 10, endDay := 5 }
  match AppFrame.Validation.validate invalidRange with
  | .ok _ => throw <| IO.userError "FAIL [DateRangeModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "DateRangeModel error count" (errs.size == 2)
    assertTrue "DateRangeModel email field" (errs[0]!.field == some "email" && errs[0]!.code == "invalid_email")
    assertTrue "DateRangeModel endDay field" (errs[1]!.field == some "endDay" && errs[1]!.code == "invalid_range")

  -- Derived ToString on Primitive and nested Primitive wrapper
  assertTrue "ToString Uuid" (toString uuid == "01950000-0000-7000-8000-000000000001")
  assertTrue "ToString Version" (toString version == "0")
  assertTrue "ToString nested Primitive" (s!"{validContact.wrapped}" == "wrap@example.com")

  -- Derived Hashable on Primitive and Model
  let uuidSet : Std.HashSet AppFrame.Primitives.Uuid := Std.HashSet.ofList [uuid, uuid]
  assertTrue "HashSet Primitive size" (uuidSet.size == 1 && uuidSet.contains uuid)
  let contactSet : Std.HashSet ContactModel := Std.HashSet.ofList [validContact, validContact]
  assertTrue "HashSet Model size" (contactSet.size == 1 && contactSet.contains validContact)

  -- AppFrame.Zod scalar and container schemas
  assertTrue "Zod String" (AppFrame.Zod.toZodString String == "z.string()")
  assertTrue "Zod Bool" (AppFrame.Zod.toZodString Bool == "z.boolean()")
  assertTrue "Zod Int64" (AppFrame.Zod.toZodString Int64 == "z.number().int()")
  assertTrue "Zod Nat" (AppFrame.Zod.toZodString Nat == "z.number().int().min(0)")
  assertTrue "Zod Float" (AppFrame.Zod.toZodString Float == "z.number()")
  let expectedTimestampZod :=
    "z.codec(z.iso.datetime({ offset: true }), z.date(), { decode: (s) => new Date(s), encode: (d) => d.toISOString() })"
  assertTrue "Zod Timestamp" (AppFrame.Zod.toZodString Std.Time.Timestamp == expectedTimestampZod)
  assertTrue "Zod isoDatetimeAsTemporalInstant" (AppFrame.Zod.ZodExpr.isoDatetimeAsTemporalInstant.render ==
    "z.codec(z.iso.datetime({ offset: true }), z.instanceof(Temporal.Instant), { decode: (s) => Temporal.Instant.from(s), encode: (t) => t.toString() })")
  assertTrue "Zod PlainDate" (AppFrame.Zod.toZodString Std.Time.PlainDate == "z.iso.date()")
  assertTrue "Zod Option String" (AppFrame.Zod.toZodString (Option String) == "z.exactOptional(z.string())")
  assertTrue "Zod Array String" (AppFrame.Zod.toZodString (Array String) == "z.array(z.string())")

  -- AppFrame.Zod primitive schemas
  assertTrue "Zod Uuid" (AppFrame.Zod.toZodString AppFrame.Primitives.Uuid == "z.uuid()")
  assertTrue "Zod EmailAddress" (AppFrame.Zod.toZodString AppFrame.Primitives.EmailAddress == "z.email().brand<\"EmailAddress\">()")
  assertTrue "Zod LanguageCode" (AppFrame.Zod.toZodString AppFrame.Primitives.LanguageCode == "z.string().regex(new RegExp(\"^[a-zA-Z]{2}$\")).brand<\"LanguageCode\">()")
  assertTrue "Zod Version" (AppFrame.Zod.toZodString AppFrame.Primitives.Version == "z.number().int().min(0).brand<\"Version\">()")
  assertTrue "Zod CreatedAt" (AppFrame.Zod.toZodString AppFrame.Primitives.CreatedAt == s!"{expectedTimestampZod}.brand<\"CreatedAt\">()")
  assertTrue "Zod UpdatedAt" (AppFrame.Zod.toZodString AppFrame.Primitives.UpdatedAt == s!"{expectedTimestampZod}.brand<\"UpdatedAt\">()")
  assertTrue "Zod DeletedAt" (AppFrame.Zod.toZodString AppFrame.Primitives.DeletedAt == s!"z.exactOptional({expectedTimestampZod}.brand<\"DeletedAt\">())")
  assertTrue "Zod ContactEmailWrapper" (AppFrame.Zod.toZodString ContactEmailWrapper == "z.email().brand<\"ContactEmailWrapper\">()")
  assertTrue "Zod InvoiceStatus" (AppFrame.Zod.toZodString InvoiceStatus == "z.enum([\"draft\", \"sent\", \"paid\"])")

  -- AppFrame.Zod model schemas (inline vs ref, collectNamed, usesBrand)
  let contactInline := AppFrame.Zod.toZodString ContactModel
  let expectedContactInline :=
    "z.object({\n  name: z.string(),\n  primary: z.email().brand<\"EmailAddress\">(),\n  secondary: z.exactOptional(z.email().brand<\"EmailAddress\">()),\n  wrapped: z.email().brand<\"ContactEmailWrapper\">(),\n})"
  assertTrue "Zod ContactModel inline" (contactInline == expectedContactInline)

  let contactRef := AppFrame.Zod.toZodRefString ContactModel
  let expectedContactRef :=
    "z.object({\n  name: z.string(),\n  primary: EmailAddressSchema,\n  secondary: z.exactOptional(EmailAddressSchema),\n  wrapped: ContactEmailWrapperSchema,\n})"
  assertTrue "Zod ContactModel ref" (contactRef == expectedContactRef)

  let namedDefs := AppFrame.Zod.schemaOf ContactModel |>.collectNamed |>.map (·.name)
  assertTrue "Zod ContactModel collectNamed" (namedDefs == #["EmailAddress", "ContactEmailWrapper", "ContactModel"])
  assertTrue "Zod ContactModel usesBrand" (AppFrame.Zod.schemaOf ContactModel |>.usesBrand)
  assertTrue "Zod Uuid usesBrand false" (!(AppFrame.Zod.schemaOf AppFrame.Primitives.Uuid |>.usesBrand))

  -- Validatable on Uuid, LanguageCode, Version, CreatedAt, UpdatedAt, DeletedAt
  assertTrue "Uuid valid" ((AppFrame.Validation.validate uuid).isOk)
  assertTrue "Uuid invalid" (!(AppFrame.Primitives.Uuid.parse "not-a-uuid").isOk)
  assertTrue "LanguageCode valid" ((AppFrame.Validation.validate lang).isOk)
  assertTrue "LanguageCode FI valid" ((AppFrame.Primitives.LanguageCode.parse "FI").isOk)
  assertTrue "LanguageCode invalid" (!(AppFrame.Primitives.LanguageCode.parse "eng").isOk)
  assertTrue "LanguageCode digits invalid" (!(AppFrame.Primitives.LanguageCode.parse "1a").isOk)
  assertTrue "LanguageCode empty invalid" (!(AppFrame.Primitives.LanguageCode.parse "").isOk)
  assertTrue "Version valid" ((AppFrame.Validation.validate version).isOk)
  assertTrue "Version negative" (!(AppFrame.Validation.validate ({ value := -1 } : AppFrame.Primitives.Version)).isOk)
  assertTrue "CreatedAt valid" ((AppFrame.Validation.validate createdAt).isOk)
  assertTrue "UpdatedAt valid" ((AppFrame.Validation.validate updatedAt).isOk)
  assertTrue "DeletedAt valid" ((AppFrame.Validation.validate deletedAt).isOk)

  -- Validation combinator chaining & error accumulation
  let validateTag := AppFrame.Validation.andBoth
    (AppFrame.Validation.minLength 3)
    (AppFrame.Validation.maxLength 5)
  assertTrue "Validation tag ok" ((validateTag "abcd").isOk)
  match validateTag "a" with
  | .ok _ => throw <| IO.userError "FAIL [Validation tag minLength]"
  | .errors errs =>
    assertTrue "Validation tag minLength code" (errs.size == 1 && errs[0]!.code == "min_length")
  let validateRate := AppFrame.Validation.andBoth
    (AppFrame.Validation.finite "invalid_number" "must be finite")
    (AppFrame.Validation.minFloat 0)
  match validateRate (0.0 / 0.0) with
  | .ok _ => throw <| IO.userError "FAIL [Validation float NaN]"
  | .errors errs =>
    assertTrue "Validation float NaN accumulates" (errs.size == 2)

  -- AppFrame.Runner.RegEx FFI & Validation.pattern
  match AppFrame.Runner.RegEx.compile "^[a-z]+$" "i" with
  | .error err => throw <| IO.userError s!"FAIL [RegEx compile]: {err}"
  | .ok re =>
    assertTrue "RegEx match" (re.isMatch "Hello")
    assertTrue "RegEx no match" (!re.isMatch "Hello1")
  assertTrue "RegEx.isMatch helper" ((AppFrame.Runner.RegEx.isMatch "^[a-z]+$" "Hello" "i").toOption == some true)
  match AppFrame.Runner.RegEx.compile "[" with
  | .ok _ => throw <| IO.userError "FAIL [RegEx invalid]: expected compile error"
  | .error _ => pure ()
  assertTrue "Validation.pattern flags match"
    ((AppFrame.Validation.pattern "^[a-z]+$" "bad" "bad" "i" "AbC").isOk)
  assertTrue "ZodExpr.regex flags render"
    ((AppFrame.Zod.ZodExpr.regex .string "^[a-z]+$" "i").render == "z.string().regex(new RegExp(\"^[a-z]+$\", \"i\"))")
  assertTrue "ZodExpr.regex slash render"
    ((AppFrame.Zod.ZodExpr.regex .string "^a/b$").render == "z.string().regex(new RegExp(\"^a/b$\"))")

  -- Bidirectional codecs (AppFrame.Json + ZodExpr.codec / natAsBigInt / intAsBigInt / int64AsBigInt)
  let hugeNat : BigNat := { value := 123456789012345678901234567890 }
  assertTrue "BigNat ToJson string" (Lean.toJson hugeNat == Lean.Json.str "123456789012345678901234567890")
  assertJsonRoundtrip "BigNat" hugeNat
  assertTrue "BigNat FromJson rejects empty" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "")).isOk == false)
  assertTrue "BigNat FromJson rejects negative" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "-1")).isOk == false)
  assertTrue "BigNat FromJson rejects alpha" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "12a")).isOk == false)
  assertTrue "BigNat FromJson rejects space" ((Lean.fromJson? (α := BigNat) (Lean.Json.str " 1")).isOk == false)
  assertTrue "BigNat FromJson rejects number" ((Lean.fromJson? (α := BigNat) (Lean.toJson (42 : Nat))).isOk == false)
  let expectedBigNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(0n), { decode: (v) => BigInt(v), encode: (v) => v.toString() }).brand<\"BigNat\">()"
  assertTrue "BigNat Zod render" (AppFrame.Zod.toZodString BigNat == expectedBigNatZod)
  assertTrue "BigNat usesCodec" (AppFrame.Zod.schemaOf BigNat |>.usesCodec)
  assertTrue "BigNat usesBrand" (AppFrame.Zod.schemaOf BigNat |>.usesBrand)
  let bigModel : BigNatModel := { label := "tx", amount := hugeNat }
  assertJsonRoundtrip "BigNatModel" bigModel
  assertTrue "BigNatModel usesCodec" (AppFrame.Zod.schemaOf BigNatModel |>.usesCodec)
  assertTrue "BigNatModel ref" ((AppFrame.Zod.toZodRefString BigNatModel).contains "amount: BigNatSchema,")
  assertTrue "BigNatModel collectNamed" ((AppFrame.Zod.schemaOf BigNatModel |>.collectNamed |>.map (·.name)) == #["BigNat", "BigNatModel"])

  let validateBoundedNat := AppFrame.Validation.andBoth
    (AppFrame.Validation.minNat 1)
    (AppFrame.Validation.maxNat 100)
  assertTrue "Validation minNat/maxNat ok" ((validateBoundedNat 50).isOk)
  assertTrue "Validation minNat fail" (!(validateBoundedNat 0).isOk)
  assertTrue "Validation maxNat fail" (!(validateBoundedNat 101).isOk)
  let boundedBigIntExpr := AppFrame.Zod.ZodExpr.codec
    (wire := .regex .string "^[0-9]+$")
    (target := .maxBigInt (.minBigInt (.minBigInt .bigint 0) 1) 100)
    (decode := "(v) => BigInt(v)")
    (encode := "(v) => v.toString()")
  let expectedBoundedNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(0n).min(1n).max(100n), { decode: (v) => BigInt(v), encode: (v) => v.toString() })"
  assertTrue "ZodExpr.minBigInt/maxBigInt render" (boundedBigIntExpr.render == expectedBoundedNatZod)

  assertTrue "intAsString encode" (AppFrame.Json.intAsStringToJson (-42) == Lean.Json.str "-42")
  assertTrue "intAsString decode" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "-42")).toOption == some (-42))
  assertTrue "intAsString reject dash" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "-")).isOk == false)
  assertTrue "intAsString reject plus" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "+1")).isOk == false)

  assertTrue "int64AsString encode min" (AppFrame.Json.int64AsStringToJson Int64.minValue == Lean.Json.str "-9223372036854775808")
  assertTrue "int64AsString decode min" ((AppFrame.Json.int64AsStringFromJson? (Lean.Json.str "-9223372036854775808")).toOption == some Int64.minValue)
  assertTrue "int64AsString reject overflow" ((AppFrame.Json.int64AsStringFromJson? (Lean.Json.str "9223372036854775808")).isOk == false)

  -- AppFrame.Postgres ToSqlParam / FromSqlValue
  assertTrue "ToSqlParam Uuid" (AppFrame.Postgres.toSqlParam uuid == .uuid uuid.value)
  assertTrue "ToSqlParam EmailAddress" (AppFrame.Postgres.toSqlParam email == .text email.value)
  assertTrue "ToSqlParam Version" (AppFrame.Postgres.toSqlParam version == .int64 0)
  assertTrue "ToSqlParam CreatedAt" (AppFrame.Postgres.toSqlParam createdAt == .timestamptz "1970-01-01T00:00:00Z")
  assertTrue "ToSqlParam DeletedAt none" (AppFrame.Postgres.toSqlParam deletedAt == .null)
  assertTrue "ToSqlParam DeletedAt some" (AppFrame.Postgres.toSqlParam deletedAtSet == .timestamptz "1970-01-01T00:00:00Z")
  let wrappedEmail : ContactEmailWrapper := { value := email }
  assertTrue "ToSqlParam derived Primitive" (AppFrame.Postgres.toSqlParam wrappedEmail == .text email.value)
  assertTrue "FromSqlValue Uuid" ((AppFrame.Postgres.fromSqlValue (.uuid uuid.value) |>.toOption) == some uuid)
  assertTrue "FromSqlValue EmailAddress" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some email)
  assertTrue "FromSqlValue Version" ((AppFrame.Postgres.fromSqlValue (.int64 3) |>.toOption) == some ({ value := 3 } : AppFrame.Primitives.Version))
  assertTrue "FromSqlValue CreatedAt" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some createdAt)
  assertTrue "FromSqlValue DeletedAt null" ((AppFrame.Postgres.fromSqlValue .null |>.toOption) == some deletedAt)
  assertTrue "FromSqlValue DeletedAt some" ((AppFrame.Postgres.fromSqlValue (.timestamptz "1970-01-01T00:00:00Z") |>.toOption) == some deletedAtSet)
  assertTrue "FromSqlValue derived Primitive" ((AppFrame.Postgres.fromSqlValue (.text email.value) |>.toOption) == some wrappedEmail)
  assertTrue "FromSqlValue PgTypes.Int2" ((AppFrame.Postgres.fromSqlValue (.int16 7) |>.toOption) == some ({ value := 7 } : AppFrame.Postgres.PgTypes.Int2))
  assertTrue "FromSqlValue PgTypes.Decimal" ((AppFrame.Postgres.fromSqlValue (.decimal "12.34") |>.toOption) == some ({ value := "12.34" } : AppFrame.Postgres.PgTypes.Decimal))
  assertTrue "ToSqlParam PgTypes.Bytea" (AppFrame.Postgres.toSqlParam ({ value := ByteArray.mk #[1, 2, 3] } : AppFrame.Postgres.PgTypes.Bytea) == .bytea (ByteArray.mk #[1, 2, 3]))
  assertTrue "FromSqlValue PgTypes.Bytea" ((AppFrame.Postgres.fromSqlValue (.bytea (ByteArray.mk #[1, 2, 3])) |>.toOption) == some ({ value := ByteArray.mk #[1, 2, 3] } : AppFrame.Postgres.PgTypes.Bytea))
  let testRow : AppFrame.Postgres.SqlRow := { columns := #[("id", .uuid uuid.value), ("note", .null)] }
  assertTrue "SqlRow.get ok" ((testRow.get "id" |>.toOption) == some uuid)
  assertTrue "SqlRow.get option none" ((testRow.get "note" |>.toOption) == some (none : Option String))
  assertTrue "SqlRow.getAt ok" ((testRow.getAt 0 |>.toOption) == some uuid)

  IO.println "AppFrame tests passed."
