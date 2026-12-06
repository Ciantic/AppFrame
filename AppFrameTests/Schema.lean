module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Schema

open AppFrameTests.Harness
open AppFrame.Schema (JsonSchema Schema SchemaExpr SchemaRegistry schemaOf)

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

private structure BigNatModel where
  label : String
  amount : BigNat
  deriving AppFrame.Schema.Schema

private def testSchemaQueries : IO Unit := do
  let namedDefs := schemaOf ContactModel |>.collectNamed |>.map (·.name)
  assertEq "ContactModel collectNamed" namedDefs #["EmailAddress", "ContactEmailWrapper", "ContactModel"]
  assertTrue "ContactModel usesBrand" (schemaOf ContactModel |>.usesBrand)
  assertTrue "Uuid usesBrand false" (!(schemaOf AppFrame.Primitives.Uuid |>.usesBrand))
  assertTrue "BigNat usesBrand" (schemaOf BigNat |>.usesBrand)
  assertEq "BigNatModel collectNamed"
    (schemaOf BigNatModel |>.collectNamed |>.map (·.name))
    #["BigNat", "BigNatModel"]

private def testSchemaRegistry : IO Unit := do
  -- Post-order registration & deduplication across multiple types sharing EmailAddress
  let regRes := do
    let r ← SchemaRegistry.empty.registerType ContactModel
    let r ← r.registerType AppFrame.Primitives.EmailAddress
    r.registerType BigNatModel
  let reg ←
    match regRes with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [registry]: unexpected error: {err}"
  assertEq "registry names order" reg.names
    #["EmailAddress", "ContactEmailWrapper", "ContactModel", "BigNat", "BigNatModel"]
  assertEq "registry size" reg.size 5
  assertTrue "registry find? EmailAddress" (reg.find? "EmailAddress" |>.isSome)

  -- Description upgrade when identical definition later provides a description
  let noDesc := SchemaExpr.named "Tag" .string none
  let withDesc := SchemaExpr.named "Tag" .string (some "A short tag.")
  let descReg ←
    match SchemaRegistry.empty.register noDesc >>= (·.register withDesc) with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [registry desc]: unexpected error: {err}"
  assertEq "registry description upgrade"
    (descReg.find? "Tag" |>.bind (·.description))
    (some "A short tag.")

  -- Name conflict with different definitions fails with SchemaRegistryError.nameConflict
  let conflictA := SchemaExpr.named "Dup" .string
  let conflictB := SchemaExpr.named "Dup" .int
  match SchemaRegistry.empty.register conflictA >>= (·.register conflictB) with
  | .error (.nameConflict name existing incoming) =>
    assertEq "conflict name" name "Dup"
    assertEq "conflict existing" existing .string
    assertEq "conflict incoming" incoming .int
  | .ok _ => throw <| IO.userError "FAIL [registry conflict]: expected nameConflict error"

private def testJsonSchemaAst : IO Unit := do
  let emailJs := JsonSchema.string (format := some "email") (title := some "EmailAddress")
  assertEq "JsonSchema string toJson"
    (Lean.toJson emailJs).compress
    "{\"format\":\"email\",\"title\":\"EmailAddress\",\"type\":\"string\"}"

  let objJs := JsonSchema.object
    (properties := #[
      ("email", JsonSchema.defRef "EmailAddress"),
      ("age", JsonSchema.integer (minimum := some 0))
    ])
    (required := #["email"])
    (additionalProperties := none)
  let docJs := JsonSchema.document (root := objJs) (defs := #[("EmailAddress", emailJs)])
  let docStr := (Lean.toJson docJs).compress
  assertTrue "JsonSchema document has $schema"
    (docStr.contains "\"$schema\":\"https://json-schema.org/draft/2020-12/schema\"")
  assertTrue "JsonSchema document has $defs"
    (docStr.contains "\"$defs\":{\"EmailAddress\":")
  assertTrue "JsonSchema document has $ref"
    (docStr.contains "\"$ref\":\"#/$defs/EmailAddress\"")
  assertTrue "JsonSchema document has required"
    (docStr.contains "\"required\":[\"email\"]")

  let rawWithJs := SchemaExpr.raw (zod := "z.string()") (jsonSchema := some emailJs)
  assertEq "SchemaExpr.raw with JsonSchema BEq"
    rawWithJs
    (SchemaExpr.raw (zod := "z.string()") (jsonSchema := some emailJs))

public def suite : TestSuite := {
  name := "AppFrame.Schema"
  cases := [
    { name := "schemaQueries", run := testSchemaQueries },
    { name := "schemaRegistry", run := testSchemaRegistry },
    { name := "jsonSchemaAst", run := testJsonSchemaAst }
  ]
}

end AppFrameTests.Schema
