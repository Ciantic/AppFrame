module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Schema

open AppFrameTests.Harness
open AppFrame.Schema (Schema SchemaExpr SchemaRegistry schemaOf)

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

private inductive FilterExpr where
  | eq (field : String) (value : String)
  | not (inner : FilterExpr)
  | all (items : Array FilterExpr)
  deriving AppFrame.Payload

@[test "`collectNamed` and `usesBrand` schema traversal."]
public def testSchemaQueries : IO Unit := do
  let namedDefs := schemaOf ContactModel |>.collectNamed |>.map (·.name)
  assertEq "ContactModel collectNamed" namedDefs #["EmailAddress", "ContactEmailWrapper", "ContactModel"]
  assertTrue "ContactModel usesBrand" (schemaOf ContactModel |>.usesBrand)
  assertTrue "UuidV7 usesBrand false" (!(schemaOf AppFrame.Primitives.UuidV7 |>.usesBrand))
  assertEq "UuidV7 schema" (schemaOf AppFrame.Primitives.UuidV7) .uuidv7
  assertEq "SchemaExpr.uuidv7 describe" SchemaExpr.uuidv7.describe "uuidv7"
  assertTrue "BigNat usesBrand" (schemaOf BigNat |>.usesBrand)
  assertEq "BigNatModel collectNamed"
    (schemaOf BigNatModel |>.collectNamed |>.map (·.name))
    #["BigNat", "BigNatModel"]

  -- Recursive schema queries
  let filterExpr := schemaOf FilterExpr
  assertEq "FilterExpr collectNamed" (filterExpr.collectNamed.map (·.name)) #["FilterExpr"]
  match filterExpr with
  | .named "FilterExpr" defn _ =>
    assertTrue "FilterExpr defn containsDirectRecursiveRef" defn.containsDirectRecursiveRef
    assertEq "FilterExpr defn collectRecursiveRefTargets" defn.collectRecursiveRefTargets #["FilterExpr"]
  | other => throw <| IO.userError s!"FAIL [FilterExpr]: unexpected schema {other.describe}"
  assertTrue "recursiveRef isNamedRef" (SchemaExpr.recursiveRef "Foo" |>.isNamedRef)
  assertEq "recursiveRef collectDirectRefs" (SchemaExpr.array (.recursiveRef "Foo") |>.collectDirectRefs) #["Foo"]

@[test "Schema registry."]
public def testSchemaRegistry : IO Unit := do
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
  | .error err => throw <| IO.userError s!"FAIL [registry conflict]: unexpected error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [registry conflict]: expected nameConflict error"

  -- Self-recursive schema validates cleanly
  let recReg ←
    match SchemaRegistry.empty.registerType FilterExpr with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [registry recursive]: unexpected error: {err}"
  assertTrue "self-recursive validateRefs ok" recReg.validateRefs.isOk

  -- Mutually recursive schemas validate cleanly once both are registered
  let authorSchema := SchemaExpr.named "Author" <|
    SchemaExpr.obj #[
      { name := "name", schema := .string },
      { name := "posts", schema := .array (.recursiveRef "Post") }
    ]
  let postSchema := SchemaExpr.named "Post" <|
    SchemaExpr.obj #[
      { name := "title", schema := .string },
      { name := "author", schema := .recursiveRef "Author" }
    ]
  let mutualReg ←
    match SchemaRegistry.empty.register authorSchema >>= (·.register postSchema) with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [registry mutual]: unexpected error: {err}"
  assertTrue "mutually recursive validateRefs ok" mutualReg.validateRefs.isOk

  -- Dangling ref fails validateRefs with unresolvedRef
  let danglingReg ←
    match SchemaRegistry.empty.register authorSchema with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [registry dangling]: unexpected error: {err}"
  match danglingReg.validateRefs with
  | .error (.unresolvedRef name referencedBy) =>
    assertEq "unresolvedRef name" name "Post"
    assertEq "unresolvedRef referencedBy" referencedBy "Author"
  | .error err => throw <| IO.userError s!"FAIL [registry dangling]: unexpected error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [registry dangling]: expected unresolvedRef error"

end AppFrameTests.Schema
