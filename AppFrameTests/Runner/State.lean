module

import AppFrame.Runner.State
public import AppFrameTests.Harness

namespace AppFrameTests.Runner.State

open AppFrameTests.Harness

private structure PureAppState where
  label : String
  dupA : Nat
  dupB : Nat
  deriving AppFrame.Runner.State.FromState

private def testWithState : IO Unit := do
  let state : PureAppState := { label := "state-ok", dupA := 1, dupB := 2 }
  let result ← AppFrame.Runner.State.WithState.withState state fun (label : String) => do
    pure s!"got:{label}"
  assertEq "WithState.withState" result "got:state-ok"

public def suite : TestSuite := {
  name := "AppFrame.Runner.State"
  cases := [
    { name := "withState", run := testWithState }
  ]
}

end AppFrameTests.Runner.State
