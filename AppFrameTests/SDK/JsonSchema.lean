module

import AppFrame
import AppFrame.SDK.JsonSchema
public import AppFrameTests.Harness

namespace AppFrameTests.SDK.JsonSchema

open AppFrameTests.Harness
open AppFrame.Schema (Schema SchemaExpr)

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

private inductive JsonTree where
  | leaf (value : String)
  | branch (children : Array JsonTree)
  deriving AppFrame.Payload

private def testTypesAndPrimitives : IO Unit := do
  assertEq "EmailAddress JsonSchema"
    (AppFrame.SDK.JsonSchema.ofType AppFrame.Primitives.EmailAddress |>.compress)
    "{\"description\":\"E-mail address value object.\",\"format\":\"email\",\"type\":\"string\"}"

  assertEq "EmailAddress JsonSchema with brand title"
    (AppFrame.SDK.JsonSchema.ofType AppFrame.Primitives.EmailAddress (opts := { emitBrandAsTitle := true }) |>.compress)
    "{\"description\":\"E-mail address value object.\",\"format\":\"email\",\"title\":\"EmailAddress\",\"type\":\"string\"}"

  assertEq "BigNat JsonSchema"
    (AppFrame.SDK.JsonSchema.ofType BigNat |>.compress)
    "{\"pattern\":\"^[0-9]+$\",\"type\":\"string\"}"

  assertEq "Timestamp JsonSchema"
    (AppFrame.SDK.JsonSchema.ofType Std.Time.Timestamp |>.compress)
    "{\"format\":\"date-time\",\"type\":\"string\"}"

  assertEq "Nat JsonSchema"
    (AppFrame.SDK.JsonSchema.ofType Nat |>.compress)
    "{\"minimum\":0,\"type\":\"integer\"}"

private def testDocumentEmission : IO Unit := do
  let docStr := AppFrame.SDK.JsonSchema.documentOfType ContactModel |>.compress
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

  let treeDocStr := AppFrame.SDK.JsonSchema.documentOfType JsonTree |>.compress
  assertTrue "JsonTree doc has JsonTree def"
    (treeDocStr.contains "\"JsonTree\":{")
  assertTrue "JsonTree doc emits self $ref"
    (treeDocStr.contains "\"items\":{\"$ref\":\"#/$defs/JsonTree\"}")

public def suite : TestSuite := {
  name := "AppFrame.SDK.JsonSchema"
  cases := [
    { name := "typesAndPrimitives", run := testTypesAndPrimitives },
    { name := "documentEmission", run := testDocumentEmission }
  ]
}

end AppFrameTests.SDK.JsonSchema
