module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Validation

open AppFrameTests.Harness

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Transparent

private structure ContactModel where
  name : String
  primary : AppFrame.Primitives.EmailAddress
  secondary : Option AppFrame.Primitives.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving AppFrame.Payload

private structure DateRangeModel where
  email : AppFrame.Primitives.EmailAddress
  startDay : Nat
  endDay : Nat
  deriving AppFrame.Payload

private instance : AppFrame.Validation.Validatable DateRangeModel where
  validate x :=
    (fun valid _ => valid)
      <$> AppFrame.Validation.validateFields x
      <*> AppFrame.Validation.field "endDay"
            (AppFrame.Validation.check (x.startDay <= x.endDay)
              "invalid_range" "endDay must be >= startDay" x)

private def testApplicativeAndCombinators : IO Unit := do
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

private def testDerivedModelValidation : IO Unit := do
  let validContact : ContactModel := {
    name := ""
    primary := ⟨"alice@example.com"⟩
    secondary := some ⟨"bob@example.com"⟩
    wrapped := ⟨⟨"wrap@example.com"⟩⟩
  }
  assertTrue "ContactModel valid" ((AppFrame.Validation.validate validContact).isOk)

  let invalidContact : ContactModel := {
    name := ""
    primary := ⟨"bad-email"⟩
    secondary := some ⟨"also-bad"⟩
    wrapped := ⟨⟨"nope"⟩⟩
  }
  match AppFrame.Validation.validate invalidContact with
  | .ok _ => throw <| IO.userError "FAIL [ContactModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactModel error count" (errs.size == 3)
    assertTrue "ContactModel primary field" (errs[0]!.field == some "primary" && errs[0]!.code == "invalid_email")
    assertTrue "ContactModel secondary field" (errs[1]!.field == some "secondary" && errs[1]!.code == "invalid_email")
    assertTrue "ContactModel wrapped field" (errs[2]!.field == some "wrapped" && errs[2]!.code == "invalid_email")

  let validRange : DateRangeModel := { email := ⟨"ok@example.com"⟩, startDay := 1, endDay := 5 }
  assertTrue "DateRangeModel valid" ((AppFrame.Validation.validate validRange).isOk)

  let invalidRange : DateRangeModel := { email := ⟨"bad"⟩, startDay := 10, endDay := 5 }
  match AppFrame.Validation.validate invalidRange with
  | .ok _ => throw <| IO.userError "FAIL [DateRangeModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "DateRangeModel error count" (errs.size == 2)
    assertTrue "DateRangeModel email field" (errs[0]!.field == some "email" && errs[0]!.code == "invalid_email")
    assertTrue "DateRangeModel endDay field" (errs[1]!.field == some "endDay" && errs[1]!.code == "invalid_range")

private def testChainingAndNumericBounds : IO Unit := do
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

  let validateBoundedNat := AppFrame.Validation.andBoth
    (AppFrame.Validation.minNat 1)
    (AppFrame.Validation.maxNat 100)
  assertTrue "Validation minNat/maxNat ok" ((validateBoundedNat 50).isOk)
  assertTrue "Validation minNat fail" (!(validateBoundedNat 0).isOk)
  assertTrue "Validation maxNat fail" (!(validateBoundedNat 101).isOk)

public def suite : TestSuite := {
  name := "AppFrame.Validation"
  cases := [
    { name := "applicativeAndCombinators", run := testApplicativeAndCombinators },
    { name := "derivedModelValidation", run := testDerivedModelValidation },
    { name := "chainingAndNumericBounds", run := testChainingAndNumericBounds }
  ]
}

end AppFrameTests.Validation
