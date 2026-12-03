module

import AppFrame.Validation
import AppFrame.FFI.RegEx
public import AppFrameTests.Harness

namespace AppFrameTests.FFI.RegEx

open AppFrameTests.Harness

private def testCompileAndMatch : IO Unit := do
  match AppFrame.FFI.RegEx.compile "^[a-z]+$" "i" with
  | .error err => throw <| IO.userError s!"FAIL [RegEx compile]: {err}"
  | .ok re =>
    assertTrue "RegEx match" (re.isMatch "Hello")
    assertTrue "RegEx no match" (!re.isMatch "Hello1")
  assertTrue "RegEx.isMatch helper" ((AppFrame.FFI.RegEx.isMatch "^[a-z]+$" "Hello" "i").toOption == some true)
  match AppFrame.FFI.RegEx.compile "[" with
  | .ok _ => throw <| IO.userError "FAIL [RegEx invalid]: expected compile error"
  | .error _ => pure ()

private def testValidationPattern : IO Unit := do
  assertTrue "Validation.pattern flags match"
    ((AppFrame.Validation.pattern "^[a-z]+$" "bad" "bad" "i" "AbC").isOk)

public def suite : TestSuite := {
  name := "AppFrame.FFI.RegEx"
  cases := [
    { name := "compileAndMatch", run := testCompileAndMatch },
    { name := "validationPattern", run := testValidationPattern }
  ]
}

end AppFrameTests.FFI.RegEx
