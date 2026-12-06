module

import AppFrame
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.Zod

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

private instance : Lean.ToJson BigNat where
  toJson b := AppFrame.Json.natAsStringToJson b.value

private instance : Lean.FromJson BigNat where
  fromJson? j := BigNat.mk <$> AppFrame.Json.natAsStringFromJson? j

private instance : AppFrame.Validation.Validatable BigNat where
  validate := pure

private instance : Schema BigNat where
  schema := SchemaExpr.natAsString |>.branded "BigNat"

private structure BigNatModel where
  label : String
  amount : BigNat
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

  let namedDefs := schemaOf ContactModel |>.collectNamed |>.map (·.name)
  assertTrue "Zod ContactModel collectNamed" (namedDefs == #["EmailAddress", "ContactEmailWrapper", "ContactModel"])
  assertTrue "Zod ContactModel usesBrand" (schemaOf ContactModel |>.usesBrand)
  assertTrue "Zod Uuid usesBrand false" (!(schemaOf AppFrame.Primitives.Uuid |>.usesBrand))

private def testCodecs : IO Unit := do
  let expectedBigNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(0n), { decode: (v) => BigInt(v), encode: (v) => v.toString() }).brand<\"BigNat\">()"
  assertTrue "BigNat Zod render" (Zod.toZodString BigNat == expectedBigNatZod)
  assertTrue "BigNat usesCodec" (Zod.usesCodec (schemaOf BigNat))
  assertTrue "BigNat usesBrand" (schemaOf BigNat |>.usesBrand)
  assertTrue "BigNatModel usesCodec" (Zod.usesCodec (schemaOf BigNatModel))
  assertTrue "BigNatModel ref" ((Zod.toZodRefString BigNatModel).contains "amount: BigNatSchema,")
  assertTrue "BigNatModel collectNamed" ((schemaOf BigNatModel |>.collectNamed |>.map (·.name)) == #["BigNat", "BigNatModel"])

  let boundedBigIntExpr := SchemaExpr.bigIntString (min := some 1) (max := some 100)
  let expectedBoundedNatZod :=
    "z.codec(z.string().regex(new RegExp(\"^[0-9]+$\")), z.bigint().min(1n).max(100n), { decode: (v) => BigInt(v), encode: (v) => v.toString() })"
  assertEq "SchemaExpr.bigIntString bounded render" (Zod.render boundedBigIntExpr) expectedBoundedNatZod

private def testRegistryAndEmit : IO Unit := do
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

public def suite : TestSuite := {
  name := "AppFrame.SDK.Zod"
  cases := [
    { name := "scalarsAndContainers", run := testScalarsAndContainers },
    { name := "primitivesAndModels", run := testPrimitivesAndModels },
    { name := "codecs", run := testCodecs },
    { name := "registryAndEmit", run := testRegistryAndEmit }
  ]
}

end AppFrameTests.Zod
