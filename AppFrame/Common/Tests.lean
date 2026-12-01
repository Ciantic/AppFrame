module

import Std.Data.HashSet
import AppFrame.Common

private structure ContactEmailWrapper where
  value : Common.EmailAddress
  deriving Common.Primitive

private structure ContactModel where
  name : String
  primary : Common.EmailAddress
  secondary : Option Common.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving Common.Model

private structure DateRangeModel where
  email : Common.EmailAddress
  startDay : Nat
  endDay : Nat
  deriving Common.Model

private instance : Common.Validation.Validatable DateRangeModel where
  validate x :=
    (fun valid _ => valid)
      <$> Common.Validation.validateFields x
      <*> Common.Validation.field "endDay"
            (Common.Validation.check (x.startDay <= x.endDay)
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
  let uuid : Common.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
  let email : Common.EmailAddress := { value := "billing@example.com" }
  let lang : Common.LanguageCode := { value := "en" }
  let version : Common.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : Common.CreatedAt := { value := ts }
  let updatedAt : Common.UpdatedAt := { value := ts }
  let deletedAt : Common.DeletedAt := {}
  let deletedAtSet : Common.DeletedAt := { value := some ts }
  if uuid != { value := "01950000-0000-7000-8000-000000000001" } then
    throw <| IO.userError "FAIL [Common.Uuid]"
  if email != { value := "billing@example.com" } then
    throw <| IO.userError "FAIL [Common.EmailAddress]"
  if lang != { value := "en" } then
    throw <| IO.userError "FAIL [Common.LanguageCode]"
  if version != { value := 0 } then
    throw <| IO.userError "FAIL [Common.Version]"
  if createdAt != { value := ts } || updatedAt != { value := ts } ||
     deletedAt != { value := none } || deletedAtSet != { value := some ts } then
    throw <| IO.userError "FAIL [Common timestamps]"
  if Lean.toJson uuid != Lean.Json.str "01950000-0000-7000-8000-000000000001" ||
     Lean.toJson version != Lean.toJson (0 : Int) ||
     Lean.toJson createdAt != Lean.Json.str "1970-01-01T00:00:00Z" ||
     Lean.toJson deletedAt != Lean.Json.null ||
     Lean.toJson deletedAtSet != Lean.Json.str "1970-01-01T00:00:00Z" then
    throw <| IO.userError "FAIL [Common transparent JSON encoding]"
  let date := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 29
  assertJsonRoundtrip "Common.Uuid" uuid
  assertJsonRoundtrip "Common.EmailAddress" email
  assertJsonRoundtrip "Common.LanguageCode" lang
  assertJsonRoundtrip "Common.Version" version
  assertJsonRoundtrip "Common.CreatedAt" createdAt
  assertJsonRoundtrip "Common.UpdatedAt" updatedAt
  assertJsonRoundtrip "Common.DeletedAt (none)" deletedAt
  assertJsonRoundtrip "Common.DeletedAt (some)" deletedAtSet
  assertJsonRoundtrip "Std.Time.PlainDate" date

  -- Common.Validation combinators & applicative accumulation
  let assertTrue (label : String) (cond : Bool) : IO Unit := do
    if !cond then
      throw <| IO.userError s!"FAIL [{label}]"

  let bad :=
    Prod.mk
      <$> Common.Validation.field "name" (Common.Validation.nonEmpty "")
      <*> Common.Validation.field "tag" (Common.Validation.minLength 3 "ab")
  match bad with
  | .ok _ => throw <| IO.userError "FAIL [Validate applicative]: expected errors"
  | .errors errs =>
    assertTrue "Validate error count" (errs.size == 2)
    assertTrue "Validate first field" (errs[0]!.field == some "name" && errs[0]!.code == "required")
    assertTrue "Validate second field" (errs[1]!.field == some "tag" && errs[1]!.code == "min_length")

  let good :=
    Prod.mk
      <$> Common.Validation.field "name" (Common.Validation.nonEmpty "Acme")
      <*> Common.Validation.field "tag" (Common.Validation.minLength 3 "abc")
  assertTrue "Validate success" (good == .ok ("Acme", "abc"))

  let nested := (Common.Validation.field "city" (Common.Validation.nonEmpty "")).withField "address"
  match nested with
  | .ok _ => throw <| IO.userError "FAIL [nested field]: expected error"
  | .errors errs =>
    assertTrue "nested field path" (errs.size == 1 && errs[0]!.field == some "address.city")

  assertTrue "optional none" (Common.Validation.optional Common.Validation.nonEmpty none == .ok none)
  assertTrue "optional some ok" (Common.Validation.optional Common.Validation.nonEmpty (some "hi") == .ok (some "hi"))
  assertTrue "optional some err" (!(Common.Validation.optional Common.Validation.nonEmpty (some "")).isOk)

  let itemsErr := Common.Validation.each Common.Validation.nonEmpty #["ok", "", "also-ok", ""]
  match itemsErr with
  | .ok _ => throw <| IO.userError "FAIL [each]: expected errors"
  | .errors errs =>
    assertTrue "each error count" (errs.size == 2)
    assertTrue "each index 1" (errs[0]!.field == some "[1]")
    assertTrue "each index 3" (errs[1]!.field == some "[3]")

  -- EmailAddress validation
  if !(Common.Validation.validate email).isOk then
    throw <| IO.userError "FAIL [EmailAddress valid]"
  if !(Common.EmailAddress.parse "user+tag@sub.example.com").isOk then
    throw <| IO.userError "FAIL [EmailAddress.parse valid]"
  for badEmail in ["", "plainaddress", "@example.com", "user@", "user@domain", "user@.com", "user@a..b.com", "user name@example.com"] do
    match Common.EmailAddress.parse badEmail with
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
  assertTrue "ContactModel valid" ((Common.Validation.validate validContact).isOk)

  let invalidContact : ContactModel := {
    name := ""
    primary := { value := "bad-email" }
    secondary := some { value := "also-bad" }
    wrapped := { value := { value := "nope" } }
  }
  match Common.Validation.validate invalidContact with
  | .ok _ => throw <| IO.userError "FAIL [ContactModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactModel error count" (errs.size == 3)
    assertTrue "ContactModel primary field" (errs[0]!.field == some "primary" && errs[0]!.code == "invalid_email")
    assertTrue "ContactModel secondary field" (errs[1]!.field == some "secondary" && errs[1]!.code == "invalid_email")
    assertTrue "ContactModel wrapped field" (errs[2]!.field == some "wrapped" && errs[2]!.code == "invalid_email")

  -- Cross-field Validatable override composing validateFields
  let validRange : DateRangeModel := { email := { value := "ok@example.com" }, startDay := 1, endDay := 5 }
  assertTrue "DateRangeModel valid" ((Common.Validation.validate validRange).isOk)

  let invalidRange : DateRangeModel := { email := { value := "bad" }, startDay := 10, endDay := 5 }
  match Common.Validation.validate invalidRange with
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
  let uuidSet : Std.HashSet Common.Uuid := Std.HashSet.ofList [uuid, uuid]
  assertTrue "HashSet Primitive size" (uuidSet.size == 1 && uuidSet.contains uuid)
  let contactSet : Std.HashSet ContactModel := Std.HashSet.ofList [validContact, validContact]
  assertTrue "HashSet Model size" (contactSet.size == 1 && contactSet.contains validContact)

  IO.println "Common tests passed."
