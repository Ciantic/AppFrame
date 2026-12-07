module

import AppFrame.State
public import AppFrameTests.Harness

namespace AppFrameTests.State

open AppFrameTests.Harness

private structure PureAppState where
  label : String
  dupA : Nat
  dupB : Nat
  deriving AppFrame.State.FromState

@[test "`WithState` extracts a field and threads it through the action."]
public def testWithState : IO Unit := do
  let state : PureAppState := { label := "state-ok", dupA := 1, dupB := 2 }
  let result ← AppFrame.State.WithState.withState state fun (label : String) => do
    pure s!"got:{label}"
  assertEq "WithState.withState" result "got:state-ok"

end AppFrameTests.State
