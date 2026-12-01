module

import Std.Data.HashSet
import AppFrame.Common

private structure ContactEmailWrapper where
  value : AppFrame.Common.EmailAddress
  deriving AppFrame.Common.Primitive

private structure ContactModel where
  name : String
  primary : AppFrame.Common.EmailAddress
  secondary : Option AppFrame.Common.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving AppFrame.Common.Model

private structure DateRangeModel where
  email : AppFrame.Common.EmailAddress
  startDay : Nat
  endDay : Nat
  deriving AppFrame.Common.Model

private instance : AppFrame.Common.Validation.Validatable DateRangeModel where
  validate x :=
    (fun valid _ => valid)
      <$> AppFrame.Common.Validation.validateFields x
      <*> AppFrame.Common.Validation.field "endDay"
            (AppFrame.Common.Validation.check (x.startDay <= x.endDay)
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
  let uuid : AppFrame.Common.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
  let email : AppFrame.Common.EmailAddress := { value := "billing@example.com" }
  let lang : AppFrame.Common.LanguageCode := { value := "en" }
  let version : AppFrame.Common.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : AppFrame.Common.CreatedAt := { value := ts }
  let updatedAt : AppFrame.Common.UpdatedAt := { value := ts }
  let deletedAt : AppFrame.Common.DeletedAt := {}
  let deletedAtSet : AppFrame.Common.DeletedAt := { value := some ts }
  if uuid != { value := "01950000-0000-7000-8000-000000000001" } then
    throw <| IO.userError "FAIL [AppFrame.Common.Uuid]"
  if email != { value := "billing@example.com" } then
    throw <| IO.userError "FAIL [AppFrame.Common.EmailAddress]"
  if lang != { value := "en" } then
    throw <| IO.userError "FAIL [AppFrame.Common.LanguageCode]"
  if version != { value := 0 } then
    throw <| IO.userError "FAIL [AppFrame.Common.Version]"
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
  assertJsonRoundtrip "AppFrame.Common.Uuid" uuid
  assertJsonRoundtrip "AppFrame.Common.EmailAddress" email
  assertJsonRoundtrip "AppFrame.Common.LanguageCode" lang
  assertJsonRoundtrip "AppFrame.Common.Version" version
  assertJsonRoundtrip "AppFrame.Common.CreatedAt" createdAt
  assertJsonRoundtrip "AppFrame.Common.UpdatedAt" updatedAt
  assertJsonRoundtrip "AppFrame.Common.DeletedAt (none)" deletedAt
  assertJsonRoundtrip "AppFrame.Common.DeletedAt (some)" deletedAtSet
  assertJsonRoundtrip "Std.Time.PlainDate" date

  -- AppFrame.Common.Validation combinators & applicative accumulation
  let assertTrue (label : String) (cond : Bool) : IO Unit := do
    if !cond then
      throw <| IO.userError s!"FAIL [{label}]"

  let bad :=
    Prod.mk
      <$> AppFrame.Common.Validation.field "name" (AppFrame.Common.Validation.nonEmpty "")
      <*> AppFrame.Common.Validation.field "tag" (AppFrame.Common.Validation.minLength 3 "ab")
  match bad with
  | .ok _ => throw <| IO.userError "FAIL [Validate applicative]: expected errors"
  | .errors errs =>
    assertTrue "Validate error count" (errs.size == 2)
    assertTrue "Validate first field" (errs[0]!.field == some "name" && errs[0]!.code == "required")
    assertTrue "Validate second field" (errs[1]!.field == some "tag" && errs[1]!.code == "min_length")

  let good :=
    Prod.mk
      <$> AppFrame.Common.Validation.field "name" (AppFrame.Common.Validation.nonEmpty "Acme")
      <*> AppFrame.Common.Validation.field "tag" (AppFrame.Common.Validation.minLength 3 "abc")
  assertTrue "Validate success" (good == .ok ("Acme", "abc"))

  let nested := (AppFrame.Common.Validation.field "city" (AppFrame.Common.Validation.nonEmpty "")).withField "address"
  match nested with
  | .ok _ => throw <| IO.userError "FAIL [nested field]: expected error"
  | .errors errs =>
    assertTrue "nested field path" (errs.size == 1 && errs[0]!.field == some "address.city")

  assertTrue "optional none" (AppFrame.Common.Validation.optional AppFrame.Common.Validation.nonEmpty none == .ok none)
  assertTrue "optional some ok" (AppFrame.Common.Validation.optional AppFrame.Common.Validation.nonEmpty (some "hi") == .ok (some "hi"))
  assertTrue "optional some err" (!(AppFrame.Common.Validation.optional AppFrame.Common.Validation.nonEmpty (some "")).isOk)

  let itemsErr := AppFrame.Common.Validation.each AppFrame.Common.Validation.nonEmpty #["ok", "", "also-ok", ""]
  match itemsErr with
  | .ok _ => throw <| IO.userError "FAIL [each]: expected errors"
  | .errors errs =>
    assertTrue "each error count" (errs.size == 2)
    assertTrue "each index 1" (errs[0]!.field == some "[1]")
    assertTrue "each index 3" (errs[1]!.field == some "[3]")

  -- EmailAddress validation
  if !(AppFrame.Common.Validation.validate email).isOk then
    throw <| IO.userError "FAIL [EmailAddress valid]"
  if !(AppFrame.Common.EmailAddress.parse "user+tag@sub.example.com").isOk then
    throw <| IO.userError "FAIL [EmailAddress.parse valid]"
  for badEmail in ["", "plainaddress", "@example.com", "user@", "user@domain", "user@.com", "user@a..b.com", "user name@example.com"] do
    match AppFrame.Common.EmailAddress.parse badEmail with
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
  assertTrue "ContactModel valid" ((AppFrame.Common.Validation.validate validContact).isOk)

  let invalidContact : ContactModel := {
    name := ""
    primary := { value := "bad-email" }
    secondary := some { value := "also-bad" }
    wrapped := { value := { value := "nope" } }
  }
  match AppFrame.Common.Validation.validate invalidContact with
  | .ok _ => throw <| IO.userError "FAIL [ContactModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactModel error count" (errs.size == 3)
    assertTrue "ContactModel primary field" (errs[0]!.field == some "primary" && errs[0]!.code == "invalid_email")
    assertTrue "ContactModel secondary field" (errs[1]!.field == some "secondary" && errs[1]!.code == "invalid_email")
    assertTrue "ContactModel wrapped field" (errs[2]!.field == some "wrapped" && errs[2]!.code == "invalid_email")

  -- Cross-field Validatable override composing validateFields
  let validRange : DateRangeModel := { email := { value := "ok@example.com" }, startDay := 1, endDay := 5 }
  assertTrue "DateRangeModel valid" ((AppFrame.Common.Validation.validate validRange).isOk)

  let invalidRange : DateRangeModel := { email := { value := "bad" }, startDay := 10, endDay := 5 }
  match AppFrame.Common.Validation.validate invalidRange with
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
  let uuidSet : Std.HashSet AppFrame.Common.Uuid := Std.HashSet.ofList [uuid, uuid]
  assertTrue "HashSet Primitive size" (uuidSet.size == 1 && uuidSet.contains uuid)
  let contactSet : Std.HashSet ContactModel := Std.HashSet.ofList [validContact, validContact]
  assertTrue "HashSet Model size" (contactSet.size == 1 && contactSet.contains validContact)

  IO.println "Common tests passed."
