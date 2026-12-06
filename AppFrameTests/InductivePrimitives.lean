module

import Std.Data.HashSet
public import AppFrame
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.InductivePrimitives

open AppFrameTests.Harness

private inductive InvoiceStatus where
  | draft
  | sent
  | paid
  deriving AppFrame.DbColumn

public inductive PublicPriority where
  | low
  | high
  deriving AppFrame.DbColumn

private inductive PaymentMethod where
  | cash
  | bankTransfer (iban : String)
  | card (last4 : String) (brand : String)
  deriving AppFrame.DbColumn

public inductive PublicEvent where
  | created
  | renamed (newName : String)
  deriving AppFrame.DbColumn

private inductive CustomSqlTag where
  | alpha (code : String)
  | beta
  deriving AppFrame.DbColumn

private instance : AppFrame.Postgres.PgType CustomSqlTag where
  pgType := .text

private instance : AppFrame.Postgres.ToSqlValue CustomSqlTag where
  toSqlValue
    | .alpha c => .text s!"alpha:{c}"
    | .beta => .text "beta"

private instance : AppFrame.Postgres.FromSqlValue CustomSqlTag where
  fromSqlValue
    | .text "beta" => .ok .beta
    | .text s =>
      if s.startsWith "alpha:" then .ok (.alpha (s.drop 6).toString)
      else .error s!"unexpected tag '{s}'"
    | v => AppFrame.Postgres.expectMismatch "text" v

private instance : AppFrame.Schema.Schema CustomSqlTag where
  schema := .string

private inductive CustomJsonOverridden where
  | one (x : String)
  | two
  deriving AppFrame.DbColumn

private instance : Lean.ToJson CustomJsonOverridden where
  toJson
    | .one x => Lean.Json.str s!"one:{x}"
    | .two => Lean.Json.str "two"

private instance : Lean.FromJson CustomJsonOverridden where
  fromJson?
    | .str "two" => .ok .two
    | .str s =>
      if s.startsWith "one:" then .ok (.one (s.drop 4).toString)
      else .error s!"unexpected '{s}'"
    | _ => .error "expected string"

private inductive RecursiveExpr where
  | lit (n : Int)
  | neg (inner : RecursiveExpr)
  deriving AppFrame.DbColumn

private structure InductiveOrderModel where
  id : AppFrame.Primitives.Uuid
  status : InvoiceStatus
  payment : PaymentMethod
  deriving AppFrame.DbTable

public inductive ContactChannel where
  | none
  | email (addr : AppFrame.Primitives.EmailAddress) (cc : Option AppFrame.Primitives.EmailAddress)
  | sms (phone : String)
  deriving AppFrame.Payload

private structure NotificationModel where
  title : String
  channel : ContactChannel
  deriving AppFrame.Payload

private def testNullaryEnums : IO Unit := do
  assertTrue "InvoiceStatus ToJson" (Lean.toJson InvoiceStatus.sent == Lean.Json.str "sent")
  assertJsonRoundtrip "InvoiceStatus.draft" InvoiceStatus.draft
  assertJsonRoundtrip "InvoiceStatus.sent" InvoiceStatus.sent
  assertJsonRoundtrip "InvoiceStatus.paid" InvoiceStatus.paid
  assertTrue "InvoiceStatus Zod" (AppFrame.SDK.Zod.toZodString InvoiceStatus == "z.enum([\"draft\", \"sent\", \"paid\"])")
  assertTrue "InvoiceStatus PgType" (AppFrame.Postgres.PgType.pgType InvoiceStatus == .text)
  assertTrue "InvoiceStatus PgType nullable" (!(AppFrame.Postgres.PgType.nullable InvoiceStatus))
  assertTrue "InvoiceStatus ToSqlValue" (AppFrame.Postgres.toSqlValue InvoiceStatus.paid == .text "paid")
  assertTrue "InvoiceStatus FromSqlValue ok" ((AppFrame.Postgres.fromSqlValue (.text "sent") |>.toOption) == some InvoiceStatus.sent)
  assertTrue "InvoiceStatus FromSqlValue unknown" ((AppFrame.Postgres.fromSqlValue (α := InvoiceStatus) (.text "void")).isOk == false)
  assertTrue "InvoiceStatus FromSqlValue mismatch" ((AppFrame.Postgres.fromSqlValue (α := InvoiceStatus) (.int64 1)).isOk == false)
  let statusSet : Std.HashSet InvoiceStatus := Std.HashSet.ofList [.draft, .draft, .paid]
  assertTrue "InvoiceStatus HashSet" (statusSet.size == 2 && statusSet.contains .draft && statusSet.contains .paid)

  assertTrue "PublicPriority PgType" (AppFrame.Postgres.PgType.pgType PublicPriority == .text)
  assertTrue "PublicPriority ToSqlValue" (AppFrame.Postgres.toSqlValue PublicPriority.high == .text "high")
  assertTrue "PublicPriority FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.text "low") |>.toOption) == some PublicPriority.low)
  assertTrue "PublicPriority Zod" (AppFrame.SDK.Zod.toZodString PublicPriority == "z.enum([\"low\", \"high\"])")
  assertJsonRoundtrip "PublicPriority" PublicPriority.high

private def testTaggedUnions : IO Unit := do
  let pmCash : PaymentMethod := .cash
  let pmBank : PaymentMethod := .bankTransfer "FI2112345600000785"
  let pmCard : PaymentMethod := .card "4242" "visa"
  assertTrue "PaymentMethod.cash json" (Lean.toJson pmCash == Lean.Json.mkObj [("kind", Lean.Json.str "cash")])
  assertTrue "PaymentMethod.bankTransfer json"
    (Lean.toJson pmBank == Lean.Json.mkObj [("kind", Lean.Json.str "bankTransfer"), ("iban", Lean.Json.str "FI2112345600000785")])
  assertTrue "PaymentMethod.card json"
    (Lean.toJson pmCard == Lean.Json.mkObj [("kind", Lean.Json.str "card"), ("last4", Lean.Json.str "4242"), ("brand", Lean.Json.str "visa")])
  assertJsonRoundtrip "PaymentMethod.cash" pmCash
  assertJsonRoundtrip "PaymentMethod.bankTransfer" pmBank
  assertJsonRoundtrip "PaymentMethod.card" pmCard
  assertTrue "PaymentMethod PgType" (AppFrame.Postgres.PgType.pgType PaymentMethod == .jsonb)
  assertTrue "PaymentMethod ToSqlValue" (AppFrame.Postgres.toSqlValue pmCard == .jsonb (Lean.toJson pmCard))
  assertTrue "PaymentMethod FromSqlValue jsonb" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson pmCard)) |>.toOption) == some pmCard)
  assertTrue "PaymentMethod FromSqlValue json" ((AppFrame.Postgres.fromSqlValue (.json (Lean.toJson pmBank)) |>.toOption) == some pmBank)
  assertTrue "PaymentMethod FromSqlValue mismatch" ((AppFrame.Postgres.fromSqlValue (α := PaymentMethod) (.text "cash")).isOk == false)
  let pmSet : Std.HashSet PaymentMethod := Std.HashSet.ofList [pmCash, pmCard, pmCard]
  assertTrue "PaymentMethod HashSet" (pmSet.size == 2 && pmSet.contains pmCard)
  let expectedPmZod :=
    "z.discriminatedUnion(\"kind\", [z.object({\n  kind: z.literal(\"cash\"),\n}), z.object({\n  kind: z.literal(\"bankTransfer\"),\n  iban: z.string(),\n}), z.object({\n  kind: z.literal(\"card\"),\n  last4: z.string(),\n  brand: z.string(),\n})])"
  assertTrue "PaymentMethod Zod" (AppFrame.SDK.Zod.toZodString PaymentMethod == expectedPmZod)

  let pubEvt : PublicEvent := .renamed "Acme"
  assertJsonRoundtrip "PublicEvent" pubEvt
  assertTrue "PublicEvent PgType" (AppFrame.Postgres.PgType.pgType PublicEvent == .jsonb)
  assertTrue "PublicEvent ToSqlValue" (AppFrame.Postgres.toSqlValue pubEvt == .jsonb (Lean.toJson pubEvt))
  assertTrue "PublicEvent FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson pubEvt)) |>.toOption) == some pubEvt)
  assertTrue "PublicEvent Zod" (AppFrame.SDK.Zod.toZodString PublicEvent == "z.discriminatedUnion(\"kind\", [z.object({\n  kind: z.literal(\"created\"),\n}), z.object({\n  kind: z.literal(\"renamed\"),\n  newName: z.string(),\n})])")

  let omittedCcJson := Lean.Json.mkObj [("kind", Lean.Json.str "email"), ("addr", Lean.Json.str "a@b.com")]
  assertTrue "ContactChannel omitted Option" ((Lean.fromJson? (α := ContactChannel) omittedCcJson |>.toOption) == some (.email ⟨"a@b.com"⟩ none))

private def testOverridesAndRecursive : IO Unit := do
  assertTrue "CustomSqlTag PgType override" (AppFrame.Postgres.PgType.pgType CustomSqlTag == .text)
  assertTrue "CustomSqlTag ToSqlValue override" (AppFrame.Postgres.toSqlValue (CustomSqlTag.alpha "xyz") == .text "alpha:xyz")
  assertTrue "CustomSqlTag FromSqlValue override" ((AppFrame.Postgres.fromSqlValue (.text "alpha:xyz") |>.toOption) == some (CustomSqlTag.alpha "xyz"))
  assertTrue "CustomSqlTag Zod override" (AppFrame.SDK.Zod.toZodString CustomSqlTag == "z.string()")

  let customJsonVal : CustomJsonOverridden := .one "abc"
  assertTrue "CustomJsonOverridden ToSqlValue picks up custom ToJson"
    (AppFrame.Postgres.toSqlValue customJsonVal == .jsonb (Lean.Json.str "one:abc"))
  assertTrue "CustomJsonOverridden FromSqlValue picks up custom FromJson"
    ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.Json.str "one:abc")) |>.toOption) == some customJsonVal)

  let recExpr : RecursiveExpr := .neg (.lit 42)
  assertTrue "RecursiveExpr json"
    (Lean.toJson recExpr == Lean.Json.mkObj [("kind", Lean.Json.str "neg"), ("inner", Lean.Json.mkObj [("kind", Lean.Json.str "lit"), ("n", Lean.toJson (42 : Int))])])
  assertJsonRoundtrip "RecursiveExpr" recExpr
  assertTrue "RecursiveExpr PgType" (AppFrame.Postgres.PgType.pgType RecursiveExpr == .jsonb)
  assertTrue "RecursiveExpr FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson recExpr)) |>.toOption) == some recExpr)
  assertTrue "RecursiveExpr Zod getter"
    ((AppFrame.SDK.Zod.toZodRefString RecursiveExpr).contains "get inner() { return RecursiveExprSchema; },")

private def testModelAndValidationIntegration : IO Unit := do
  let orderCols := (AppFrame.Postgres.Table.schema (α := InductiveOrderModel)).columns
  assertTrue "InductiveOrderModel status col text" (orderCols.any fun c => c.name == "status" && c.pgType == .text)
  assertTrue "InductiveOrderModel payment col jsonb" (orderCols.any fun c => c.name == "payment" && c.pgType == .jsonb)
  let orderRef := AppFrame.SDK.Zod.toZodRefString InductiveOrderModel
  assertTrue "InductiveOrderModel Zod ref status" (orderRef.contains "status: InvoiceStatusSchema,")
  assertTrue "InductiveOrderModel Zod ref payment" (orderRef.contains "payment: PaymentMethodSchema,")
  let orderNamed := AppFrame.Schema.schemaOf InductiveOrderModel |>.collectNamed |>.map (·.name)
  assertTrue "InductiveOrderModel collectNamed" (orderNamed == #["InvoiceStatus", "PaymentMethod", "InductiveOrderModel"])

  assertTrue "ContactChannel.none valid" ((AppFrame.Validation.validate ContactChannel.none).isOk)
  assertTrue "ContactChannel.sms valid" ((AppFrame.Validation.validate (ContactChannel.sms "123")).isOk)
  assertTrue "ContactChannel.email valid"
    ((AppFrame.Validation.validate (ContactChannel.email ⟨"a@b.com"⟩ (some ⟨"c@d.com"⟩))).isOk)
  match AppFrame.Validation.validate (ContactChannel.email ⟨"bad1"⟩ (some ⟨"bad2"⟩)) with
  | .ok _ => throw <| IO.userError "FAIL [ContactChannel.email invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactChannel.email error count" (errs.size == 2)
    assertTrue "ContactChannel.email addr field" (errs[0]!.field == some "addr" && errs[0]!.code == "invalid_email")
    assertTrue "ContactChannel.email cc field" (errs[1]!.field == some "cc" && errs[1]!.code == "invalid_email")
  let badNotif : NotificationModel := { title := "hi", channel := .email ⟨"nope"⟩ none }
  match AppFrame.Validation.validate badNotif with
  | .ok _ => throw <| IO.userError "FAIL [NotificationModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "NotificationModel nested path" (errs.size == 1 && errs[0]!.field == some "channel.addr" && errs[0]!.code == "invalid_email")

public def suite : TestSuite := {
  name := "AppFrame.InductivePrimitives"
  cases := [
    { name := "nullaryEnums", run := testNullaryEnums },
    { name := "taggedUnions", run := testTaggedUnions },
    { name := "overridesAndRecursive", run := testOverridesAndRecursive },
    { name := "modelAndValidationIntegration", run := testModelAndValidationIntegration }
  ]
}

end AppFrameTests.InductivePrimitives
