module

import Std.Data.HashSet
public import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.InductivePrimitives

open AppFrameTests.Harness

private inductive InvoiceStatus where
  | draft
  | sent
  | paid
  deriving AppFrame.Primitive

public inductive PublicPriority where
  | low
  | high
  deriving AppFrame.Primitive

private inductive PaymentMethod where
  | cash
  | note : String → PaymentMethod
  | coords : Int → Int → PaymentMethod
  | bankTransfer (iban : String)
  | card (last4 : String) (brand : String)
  deriving AppFrame.Primitive

public inductive PublicEvent where
  | created
  | renamed (newName : String)
  deriving AppFrame.Primitive

private inductive CustomSqlTag where
  | alpha (code : String)
  | beta
  deriving AppFrame.Primitive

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

private instance : AppFrame.Zod.ZodSchema CustomSqlTag where
  schema := .raw "z.string()"

private inductive RecursiveExpr where
  | lit (n : Int)
  | neg (inner : RecursiveExpr)
  deriving AppFrame.Primitive

private structure InductiveOrderModel where
  id : AppFrame.Primitives.Uuid
  status : InvoiceStatus
  payment : PaymentMethod
  deriving AppFrame.Model, AppFrame.Postgres.Table

public inductive ContactChannel where
  | none
  | rawEmail : AppFrame.Primitives.EmailAddress → ContactChannel
  | pair : AppFrame.Primitives.EmailAddress → AppFrame.Primitives.EmailAddress → ContactChannel
  | email (addr : AppFrame.Primitives.EmailAddress) (cc : Option AppFrame.Primitives.EmailAddress)
  | sms (phone : String)
  deriving AppFrame.Primitive

private structure NotificationModel where
  title : String
  channel : ContactChannel
  deriving AppFrame.Model

private def testNullaryEnums : IO Unit := do
  assertTrue "InvoiceStatus ToJson" (Lean.toJson InvoiceStatus.sent == Lean.Json.str "sent")
  assertJsonRoundtrip "InvoiceStatus.draft" InvoiceStatus.draft
  assertJsonRoundtrip "InvoiceStatus.sent" InvoiceStatus.sent
  assertJsonRoundtrip "InvoiceStatus.paid" InvoiceStatus.paid
  assertTrue "InvoiceStatus Zod" (AppFrame.Zod.toZodString InvoiceStatus == "z.enum([\"draft\", \"sent\", \"paid\"])")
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
  assertTrue "PublicPriority Zod" (AppFrame.Zod.toZodString PublicPriority == "z.enum([\"low\", \"high\"])")
  assertJsonRoundtrip "PublicPriority" PublicPriority.high

private def testTaggedUnions : IO Unit := do
  let pmCash : PaymentMethod := .cash
  let pmNote : PaymentMethod := .note "hello"
  let pmCoords : PaymentMethod := .coords 10 (-20)
  let pmBank : PaymentMethod := .bankTransfer "FI2112345600000785"
  let pmCard : PaymentMethod := .card "4242" "visa"
  assertJsonRoundtrip "PaymentMethod.cash" pmCash
  assertJsonRoundtrip "PaymentMethod.note" pmNote
  assertJsonRoundtrip "PaymentMethod.coords" pmCoords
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
    "z.union([z.literal(\"cash\"), z.object({\n  note: z.string(),\n}), z.object({\n  coords: z.tuple([z.number().int(), z.number().int()]),\n}), z.object({\n  bankTransfer: z.object({\n    iban: z.string(),\n  }),\n}), z.object({\n  card: z.object({\n    last4: z.string(),\n    brand: z.string(),\n  }),\n})])"
  assertTrue "PaymentMethod Zod" (AppFrame.Zod.toZodString PaymentMethod == expectedPmZod)

  let pubEvt : PublicEvent := .renamed "Acme"
  assertJsonRoundtrip "PublicEvent" pubEvt
  assertTrue "PublicEvent PgType" (AppFrame.Postgres.PgType.pgType PublicEvent == .jsonb)
  assertTrue "PublicEvent ToSqlValue" (AppFrame.Postgres.toSqlValue pubEvt == .jsonb (Lean.toJson pubEvt))
  assertTrue "PublicEvent FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson pubEvt)) |>.toOption) == some pubEvt)
  assertTrue "PublicEvent Zod" (AppFrame.Zod.toZodString PublicEvent == "z.union([z.literal(\"created\"), z.object({\n  renamed: z.object({\n    newName: z.string(),\n  }),\n})])")

private def testOverridesAndRecursive : IO Unit := do
  assertTrue "CustomSqlTag PgType override" (AppFrame.Postgres.PgType.pgType CustomSqlTag == .text)
  assertTrue "CustomSqlTag ToSqlValue override" (AppFrame.Postgres.toSqlValue (CustomSqlTag.alpha "xyz") == .text "alpha:xyz")
  assertTrue "CustomSqlTag FromSqlValue override" ((AppFrame.Postgres.fromSqlValue (.text "alpha:xyz") |>.toOption) == some (CustomSqlTag.alpha "xyz"))
  assertTrue "CustomSqlTag Zod override" (AppFrame.Zod.toZodString CustomSqlTag == "z.string()")

  let recExpr : RecursiveExpr := .neg (.lit 42)
  assertJsonRoundtrip "RecursiveExpr" recExpr
  assertTrue "RecursiveExpr PgType" (AppFrame.Postgres.PgType.pgType RecursiveExpr == .jsonb)
  assertTrue "RecursiveExpr FromSqlValue" ((AppFrame.Postgres.fromSqlValue (.jsonb (Lean.toJson recExpr)) |>.toOption) == some recExpr)

private def testModelAndValidationIntegration : IO Unit := do
  let orderCols := (AppFrame.Postgres.Table.schema (α := InductiveOrderModel)).columns
  assertTrue "InductiveOrderModel status col text" (orderCols.any fun c => c.name == "status" && c.pgType == .text)
  assertTrue "InductiveOrderModel payment col jsonb" (orderCols.any fun c => c.name == "payment" && c.pgType == .jsonb)
  let orderRef := AppFrame.Zod.toZodRefString InductiveOrderModel
  assertTrue "InductiveOrderModel Zod ref status" (orderRef.contains "status: InvoiceStatusSchema,")
  assertTrue "InductiveOrderModel Zod ref payment" (orderRef.contains "payment: PaymentMethodSchema,")
  let orderNamed := AppFrame.Zod.schemaOf InductiveOrderModel |>.collectNamed |>.map (·.name)
  assertTrue "InductiveOrderModel collectNamed" (orderNamed == #["InvoiceStatus", "PaymentMethod", "InductiveOrderModel"])

  assertTrue "ContactChannel.none valid" ((AppFrame.Validation.validate ContactChannel.none).isOk)
  assertTrue "ContactChannel.sms valid" ((AppFrame.Validation.validate (ContactChannel.sms "123")).isOk)
  assertTrue "ContactChannel.email valid"
    ((AppFrame.Validation.validate (ContactChannel.email ⟨"a@b.com"⟩ (some ⟨"c@d.com"⟩))).isOk)
  match AppFrame.Validation.validate (ContactChannel.email ⟨"bad1"⟩ (some ⟨"bad2"⟩)) with
  | .ok _ => throw <| IO.userError "FAIL [ContactChannel.email invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactChannel.email error count" (errs.size == 2)
    assertTrue "ContactChannel.email addr field" (errs[0]!.field == some "email.addr" && errs[0]!.code == "invalid_email")
    assertTrue "ContactChannel.email cc field" (errs[1]!.field == some "email.cc" && errs[1]!.code == "invalid_email")
  match AppFrame.Validation.validate (ContactChannel.rawEmail ⟨"bad"⟩) with
  | .ok _ => throw <| IO.userError "FAIL [ContactChannel.rawEmail invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactChannel.rawEmail field" (errs.size == 1 && errs[0]!.field == some "rawEmail")
  match AppFrame.Validation.validate (ContactChannel.pair ⟨"a@b.com"⟩ ⟨"bad"⟩) with
  | .ok _ => throw <| IO.userError "FAIL [ContactChannel.pair invalid]: expected errors"
  | .errors errs =>
    assertTrue "ContactChannel.pair field" (errs.size == 1 && errs[0]!.field == some "pair.[1]")
  let badNotif : NotificationModel := { title := "hi", channel := .email ⟨"nope"⟩ none }
  match AppFrame.Validation.validate badNotif with
  | .ok _ => throw <| IO.userError "FAIL [NotificationModel invalid]: expected errors"
  | .errors errs =>
    assertTrue "NotificationModel nested path" (errs.size == 1 && errs[0]!.field == some "channel.email.addr" && errs[0]!.code == "invalid_email")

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
