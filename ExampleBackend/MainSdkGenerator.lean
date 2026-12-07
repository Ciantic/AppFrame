module

import AppFrame
import AppFrame.SDK
import ExampleBackend.Router

open AppFrame

public def main (args : List String) : IO Unit := do
  let emitWireTypes := args.contains "--wire-types"
  let router ← ExampleBackend.buildRouter
  match SDK.ApiSpec.fromRouter router with
  | .error err =>
    IO.eprintln s!"Failed to extract API spec: {err}"
    IO.Process.exit 1
  | .ok spec =>
    let outDir := "sdk-ts/src/generated"
    spec.writeTs outDir (opts := { zod := { emitWireTypes } })
    IO.println s!"Wrote TypeScript SDK files to {outDir}"
