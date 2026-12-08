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

@[test "`SetState` replaces a unique field directly and through `WithCtx`."]
public def testSetState : IO Unit := do
  let state : PureAppState := { label := "before", dupA := 1, dupB := 2 }
  let updated := AppFrame.State.SetState.setState state "after"
  assertEq "SetState label" updated.label "after"
  assertEq "SetState preserves dupA" updated.dupA 1
  assertEq "SetState preserves dupB" updated.dupB 2

  let wrapped : AppFrame.State.WithCtx Bool PureAppState := { ctx := true, inner := state }
  let wrappedUpdated := AppFrame.State.SetState.setState wrapped "via-ctx"
  assertEq "WithCtx SetState inner" wrappedUpdated.inner.label "via-ctx"
  assertEq "WithCtx SetState preserves ctx" wrappedUpdated.ctx true

end AppFrameTests.State
