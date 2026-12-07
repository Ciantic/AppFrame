module

import AppFrame
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.SDK.Zod

open AppFrameTests.Harness
open AppFrame.Schema (Schema SchemaExpr SchemaRegistry schemaOf)
open AppFrame.SDK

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

private inductive ExprTree where
  | lit (value : Int)
  | not (inner : ExprTree)
  | all (items : Array ExprTree) (fallback : Option ExprTree)
  deriving AppFrame.Payload

private def testScalarsAndContainers : IO Unit := do
  assertTrue "Zod String" (Zod.toZodString String == "z.string()")
  assertTrue "Zod Bool" (Zod.toZodString Bool == "z.boolean()")
  assertTrue "Zod Int64" (Zod.toZodString Int64 == "z.number().int()")
  assertTrue "Zod Nat" (Zod.toZodString Nat == "z.number().int().min(0)")
  assertTrue "Zod Float" (Zod.toZodString Float == "z.number()")
  let expectedTimestampZod :=
    "z.codec(z.iso.datetime({ offset: true }), z.date(), { decode: (s) => new Date(s), encode: (d) => d.toISOString() })"
  assertTrue "Zod Timestamp" (Zod.toZodString Std.Time.Timestamp == expectedTimestampZod)
  assertTrue "Zod Timestamp Temporal.Instant" (Zod.toZodString Std.Time.Timestamp (timestampTarget := .temporalInstant) ==
    "z.codec(z.iso.datetime({ offset: true }), z.instanceof(Temporal.Instant), { decode: (s) => Temporal.Instant.from(s), encode: (t) => t.toString() })")
  assertTrue "Zod Timestamp isoString" (Zod.toZodString Std.Time.Timestamp (timestampTarget := .isoString) ==
    "z.iso.datetime({ offset: true })")
  assertTrue "Zod PlainDate" (Zod.toZodString Std.Time.PlainDate == "z.iso.date()")
  assertTrue "Zod Option String" (Zod.toZodString (Option String) == "z.exactOptional(z.string())")
  assertTrue "Zod Array String" (Zod.toZodString (Array String) == "z.array(z.string())")
  assertTrue "SchemaExpr.regex flags render"
    (Zod.render (SchemaExpr.regex .string "^[a-z]+$" "i") == "z.string().regex(new RegExp(\"^[a-z]+$\", \"i\"))")
  assertTrue "SchemaExpr.regex slash render"
    (Zod.render (SchemaExpr.regex .string "^a/b$") == "z.string().regex(new RegExp(\"^a/b$\"))")

private def testPrimitivesAndModels : IO Unit := do
  let expectedTimestampZod :=
    "z.codec(z.iso.datetime({ offset: true }), z.date(), { decode: (s) => new Date(s), encode: (d) => d.toISOString() })"
  assertTrue "Zod Uuid" (Zod.toZodString AppFrame.Primitives.Uuid == "z.uuid()")
  assertTrue "Zod EmailAddress" (Zod.toZodString AppFrame.Primitives.EmailAddress == "z.email().brand<\"EmailAddress\">()")
  assertTrue "Zod LanguageCode" (Zod.toZodString AppFrame.Primitives.LanguageCode == "z.string().regex(new RegExp(\"^[a-zA-Z]{2}$\")).brand<\"LanguageCode\">()")
  assertTrue "Zod Version" (Zod.toZodString AppFrame.Primitives.Version == "z.number().int().min(0).brand<\"Version\">()")
  assertTrue "Zod CreatedAt" (Zod.toZodString AppFrame.Primitives.CreatedAt == s!"{expectedTimestampZod}.brand<\"CreatedAt\">()")
  assertTrue "Zod UpdatedAt" (Zod.toZodString AppFrame.Primitives.UpdatedAt == s!"{expectedTimestampZod}.brand<\"UpdatedAt\">()")
  assertTrue "Zod DeletedAt" (Zod.toZodString AppFrame.Primitives.DeletedAt == s!"z.exactOptional({expectedTimestampZod}.brand<\"DeletedAt\">())")
  assertTrue "Zod ContactEmailWrapper" (Zod.toZodString ContactEmailWrapper == "z.email().brand<\"ContactEmailWrapper\">()")

  let contactInline := Zod.toZodString ContactModel
  let expectedContactInline :=
    "z.object({\n  name: z.string(),\n  primary: z.email().brand<\"EmailAddress\">(),\n  secondary: z.exactOptional(z.email().brand<\"EmailAddress\">()),\n  wrapped: z.email().brand<\"ContactEmailWrapper\">(),\n})"
  assertTrue "Zod ContactModel inline" (contactInline == expectedContactInline)

  let contactRef := Zod.toZodRefString ContactModel
  let expectedContactRef :=
    "z.object({\n  name: z.string(),\n  primary: EmailAddressSchema,\n  secondary: z.exactOptional(EmailAddressSchema),\n  wrapped: ContactEmailWrapperSchema,\n})"
  assertTrue "Zod ContactModel ref" (contactRef == expectedContactRef)

private def testCodecs : IO Unit := do
  let expectedBigNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(0n), { decode: (v) => BigInt(v), encode: (v) => v.toString() }).brand<\"BigNat\">()"
  assertTrue "BigNat Zod render" (Zod.toZodString BigNat == expectedBigNatZod)
  assertTrue "BigNat usesCodec" (Zod.usesCodec (schemaOf BigNat))
  assertTrue "BigNatModel usesCodec" (Zod.usesCodec (schemaOf BigNatModel))
  assertTrue "BigNatModel ref" ((Zod.toZodRefString BigNatModel).contains "amount: BigNatSchema,")

  let boundedBigIntExpr := SchemaExpr.bigIntString (min := some 1) (max := some 100)
  let expectedBoundedNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(1n).max(100n), { decode: (v) => BigInt(v), encode: (v) => v.toString() })"
  assertEq "SchemaExpr.bigIntString bounded render" (Zod.render boundedBigIntExpr) expectedBoundedNatZod

private def testRenderRefAndEmit : IO Unit := do
  -- renderRef replaces root and nested named schemas with `<Name>Schema`
  assertEq "renderRef named root"
    (Zod.renderRef (schemaOf ContactModel))
    "ContactModelSchema"
  assertEq "renderRef array of named"
    (Zod.renderRef (schemaOf (Array ContactModel)))
    "z.array(ContactModelSchema)"
  assertEq "renderRef scalar"
    (Zod.renderRef (schemaOf String))
    "z.string()"

  -- Emit TypeScript module snapshot
  let contactReg ←
    match SchemaRegistry.empty.registerType ContactModel with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [emit contact]: unexpected error: {err}"
  let expectedTs := String.intercalate "\n" [
    "// Generated by AppFrame. Do not edit.",
    "import { z } from \"zod\";",
    "",
    "/** E-mail address value object. */",
    "export const EmailAddressSchema = z.email().brand<\"EmailAddress\">();",
    "export type EmailAddress = z.infer<typeof EmailAddressSchema>;",
    "",
    "export const ContactEmailWrapperSchema = z.email().brand<\"ContactEmailWrapper\">();",
    "export type ContactEmailWrapper = z.infer<typeof ContactEmailWrapperSchema>;",
    "",
    "export const ContactModelSchema = z.object({",
    "  name: z.string(),",
    "  primary: EmailAddressSchema,",
    "  secondary: z.exactOptional(EmailAddressSchema),",
    "  wrapped: ContactEmailWrapperSchema,",
    "});",
    "export type ContactModel = z.infer<typeof ContactModelSchema>;",
    ""
  ]
  assertEq "emitModule snapshot" (Zod.emitModule (reg := contactReg)) expectedTs

  -- Emit options: wire types for codecs, custom import, no header
  let bigReg ←
    match SchemaRegistry.empty.registerType BigNat with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [emit big]: unexpected error: {err}"
  let bigTs := Zod.emitModule (opts := {
    zodImport := "zod/v4"
    header := none
    emitWireTypes := true
  }) bigReg
  assertTrue "emitModule custom import" (bigTs.startsWith "import { z } from \"zod/v4\";\n")
  assertTrue "emitModule codec wire type" (bigTs.contains "export type BigNatWire = z.input<typeof BigNatSchema>;")

  -- Empty registry emits preamble only
  assertEq "emitModule empty" (Zod.emitModule (reg := SchemaRegistry.empty))
    "// Generated by AppFrame. Do not edit.\nimport { z } from \"zod\";\n"

private def testRecursiveSchemas : IO Unit := do
  -- Derived recursive discriminatedUnion emits Zod v4 getter properties
  let exprReg ←
    match SchemaRegistry.empty.registerType ExprTree with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [recursive expr]: unexpected error: {err}"
  let exprTs := Zod.emitModule (opts := { header := none }) exprReg
  assertTrue "ExprTree has getter for inner"
    (exprTs.contains "get inner() { return ExprTreeSchema; },")
  assertTrue "ExprTree has getter for items"
    (exprTs.contains "get items() { return z.array(ExprTreeSchema); },")
  assertTrue "ExprTree has getter for optional fallback"
    (exprTs.contains "get fallback() { return z.exactOptional(ExprTreeSchema); },")
  assertTrue "ExprTree exports inferred type"
    (exprTs.contains "export type ExprTree = z.infer<typeof ExprTreeSchema>;")

  -- Mutually recursive objects with transitive codec emit wire types for both
  let authorSchema := SchemaExpr.named "Author" <|
    SchemaExpr.obj #[
      { name := "name", schema := .string },
      { name := "posts", schema := .array (.recursiveRef "Post") }
    ]
  let postSchema := SchemaExpr.named "Post" <|
    SchemaExpr.obj #[
      { name := "amount", schema := schemaOf BigNat },
      { name := "author", schema := .recursiveRef "Author" }
    ]
  let mutualReg ←
    match SchemaRegistry.empty.register authorSchema >>= (·.register postSchema) with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"FAIL [recursive mutual]: unexpected error: {err}"
  let mutualTs := Zod.emitModule (opts := { header := none, emitWireTypes := true }) mutualReg
  assertTrue "Author emits explicit type for mutual cycle"
    (mutualTs.contains "export type Author = {\n  name: string;\n  posts: Post[];\n};")
  assertTrue "Author uses z.lazy for posts"
    (mutualTs.contains "posts: z.array(z.lazy(() => PostSchema)),")
  assertTrue "Post emits explicit type for mutual cycle"
    (mutualTs.contains "export type Post = {\n  amount: BigNat;\n  author: Author;\n};")
  assertTrue "Post uses z.lazy for author"
    (mutualTs.contains "author: z.lazy(() => AuthorSchema),")
  assertTrue "Author emits Wire type via transitive codec"
    (mutualTs.contains "export type AuthorWire = z.input<typeof AuthorSchema>;")
  assertTrue "Post emits Wire type"
    (mutualTs.contains "export type PostWire = z.input<typeof PostSchema>;")

public def suite : TestSuite := {
  name := "AppFrame.SDK.Zod"
  cases := [
    { name := "scalarsAndContainers", run := testScalarsAndContainers },
    { name := "primitivesAndModels", run := testPrimitivesAndModels },
    { name := "codecs", run := testCodecs },
    { name := "renderRefAndEmit", run := testRenderRefAndEmit },
    { name := "recursiveSchemas", run := testRecursiveSchemas }
  ]
}

end AppFrameTests.SDK.Zod
