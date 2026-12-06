module

import AppFrame
import AppFrame.SDK.JsonSchema
public import AppFrameTests.Harness

namespace AppFrameTests.SDK.JsonSchema

open AppFrameTests.Harness
open AppFrame.Schema (JsonSchema Schema SchemaExpr)

private structure ContactEmailWrapper where
  value : AppFrame.Primitives.EmailAddress
  deriving AppFrame.Transparent

private structure ContactModel where
  name : String
  primary : AppFrame.Primitives.EmailAddress
  secondary : Option AppFrame.Primitives.EmailAddress := none
  wrapped : ContactEmailWrapper
  deriving AppFrame.Payload

private structure BigNat where
  value : Nat
  deriving Repr, BEq

private instance : Schema BigNat where
  schema := SchemaExpr.natAsString |>.branded "BigNat"

private def testTypesAndPrimitives : IO Unit := do
  match AppFrame.SDK.JsonSchema.ofType AppFrame.Primitives.EmailAddress with
  | .ok js =>
    assertEq "EmailAddress JsonSchema"
      js
      (JsonSchema.string (format := some "email") (description := some "E-mail address value object."))
  | .error err => throw <| IO.userError s!"FAIL [EmailAddress JsonSchema]: {err}"

  match AppFrame.SDK.JsonSchema.ofType AppFrame.Primitives.EmailAddress (opts := { emitBrandAsTitle := true }) with
  | .ok js =>
    assertEq "EmailAddress JsonSchema with brand title"
      js
      (JsonSchema.string (format := some "email") (title := some "EmailAddress") (description := some "E-mail address value object."))
  | .error err => throw <| IO.userError s!"FAIL [EmailAddress title]: {err}"

  match AppFrame.SDK.JsonSchema.ofType BigNat with
  | .ok js =>
    assertEq "BigNat JsonSchema" js (JsonSchema.string (pattern := some "^[0-9]+$"))
  | .error err => throw <| IO.userError s!"FAIL [BigNat JsonSchema]: {err}"

  match AppFrame.SDK.JsonSchema.ofType Std.Time.Timestamp with
  | .ok js =>
    assertEq "Timestamp JsonSchema" js (JsonSchema.string (format := some "date-time"))
  | .error err => throw <| IO.userError s!"FAIL [Timestamp JsonSchema]: {err}"

  match AppFrame.SDK.JsonSchema.ofType Nat with
  | .ok js =>
    assertEq "Nat JsonSchema" js (JsonSchema.integer (minimum := some 0))
  | .error err => throw <| IO.userError s!"FAIL [Nat JsonSchema]: {err}"

private def testDocumentAndRawFallback : IO Unit := do
  let doc ←
    match AppFrame.SDK.JsonSchema.documentOfType ContactModel with
    | .ok d => pure d
    | .error err => throw <| IO.userError s!"FAIL [ContactModel document]: {err}"
  let docStr := (Lean.toJson doc).compress
  assertTrue "ContactModel doc has $schema"
    (docStr.contains "\"$schema\":\"https://json-schema.org/draft/2020-12/schema\"")
  assertTrue "ContactModel doc has EmailAddress def"
    (docStr.contains "\"EmailAddress\":{")
  assertTrue "ContactModel doc has ContactEmailWrapper def"
    (docStr.contains "\"ContactEmailWrapper\":{")
  assertTrue "ContactModel doc refs EmailAddress"
    (docStr.contains "\"primary\":{\"$ref\":\"#/$defs/EmailAddress\"}")
  assertTrue "ContactModel doc required excludes secondary"
    (docStr.contains "\"required\":[\"name\",\"primary\",\"wrapped\"]")

  -- Raw fallback policy: fail by default, emitAny when configured, or use explicit override
  let rawNoOverride := SchemaExpr.raw (zod := "z.custom()")
  match AppFrame.SDK.JsonSchema.ofExpr rawNoOverride with
  | .error (.unsupportedRaw z) => assertEq "unsupportedRaw message" z "z.custom()"
  | .ok _ | .error _ => throw <| IO.userError "FAIL [raw fail]: expected unsupportedRaw error"

  match AppFrame.SDK.JsonSchema.ofExpr rawNoOverride (opts := { rawFallback := .emitAny }) with
  | .ok js => assertEq "raw emitAny" js .any
  | .error err => throw <| IO.userError s!"FAIL [raw emitAny]: {err}"

  let rawOverride := SchemaExpr.raw (zod := "z.custom()") (jsonSchema := some (JsonSchema.string (minLength := some 3)))
  match AppFrame.SDK.JsonSchema.ofExpr rawOverride with
  | .ok js => assertEq "raw override" js (JsonSchema.string (minLength := some 3))
  | .error err => throw <| IO.userError s!"FAIL [raw override]: {err}"

public def suite : TestSuite := {
  name := "AppFrame.SDK.JsonSchema"
  cases := [
    { name := "typesAndPrimitives", run := testTypesAndPrimitives },
    { name := "documentAndRawFallback", run := testDocumentAndRawFallback }
  ]
}

end AppFrameTests.SDK.JsonSchema
