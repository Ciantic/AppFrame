module

import Std.Data.HashSet
public import AppFrame
public import AppFrame.Postgres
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

private instance : AppFrame.Sql.SqlColumn .postgres CustomSqlTag where
  storage := .ok { ddlType := "text" }
  encode
    | .alpha c => .ok (.text s!"alpha:{c}")
    | .beta => .ok (.text "beta")
  decode
    | .text "beta" => .ok .beta
    | .text s =>
      if s.startsWith "alpha:" then .ok (.alpha (s.drop 6).toString)
      else .error s!"unexpected tag '{s}'"
    | v => AppFrame.Sql.expectMismatch "text" v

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
  id : AppFrame.Primitives.UuidV7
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

@[test "Nullary enums."]
public def testNullaryEnums : IO Unit := do
  assertTrue "InvoiceStatus ToJson" (Lean.toJson InvoiceStatus.sent == Lean.Json.str "sent")
  assertJsonRoundtrip "InvoiceStatus.draft" InvoiceStatus.draft
  assertJsonRoundtrip "InvoiceStatus.sent" InvoiceStatus.sent
  assertJsonRoundtrip "InvoiceStatus.paid" InvoiceStatus.paid
  assertTrue "InvoiceStatus Zod" (AppFrame.SDK.Zod.toZodString InvoiceStatus == "z.enum([\"draft\", \"sent\", \"paid\"])")
  assertTrue "InvoiceStatus Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := InvoiceStatus)).toOption.map (·.ddlType) == some "text")
  assertTrue "InvoiceStatus Postgres nullable" (!(AppFrame.Sql.SqlColumn.nullable (b := .postgres) (α := InvoiceStatus)))
  assertTrue "InvoiceStatus Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) InvoiceStatus.paid).toOption == some (.text "paid"))
  assertTrue "InvoiceStatus Postgres decode ok" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := InvoiceStatus) (.text "sent") |>.toOption) == some InvoiceStatus.sent)
  assertTrue "InvoiceStatus Postgres decode unknown" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := InvoiceStatus) (.text "void")).isOk == false)
  assertTrue "InvoiceStatus Postgres decode mismatch" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := InvoiceStatus) (.int64 1)).isOk == false)
  let statusSet : Std.HashSet InvoiceStatus := Std.HashSet.ofList [.draft, .draft, .paid]
  assertTrue "InvoiceStatus HashSet" (statusSet.size == 2 && statusSet.contains .draft && statusSet.contains .paid)

  assertTrue "PublicPriority Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := PublicPriority)).toOption.map (·.ddlType) == some "text")
  assertTrue "PublicPriority Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) PublicPriority.high).toOption == some (.text "high"))
  assertTrue "PublicPriority Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := PublicPriority) (.text "low") |>.toOption) == some PublicPriority.low)
  assertTrue "PublicPriority Zod" (AppFrame.SDK.Zod.toZodString PublicPriority == "z.enum([\"low\", \"high\"])")
  assertJsonRoundtrip "PublicPriority" PublicPriority.high

@[test "Tagged unions."]
public def testTaggedUnions : IO Unit := do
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
  assertTrue "PaymentMethod Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := PaymentMethod)).toOption.map (·.ddlType) == some "jsonb")
  assertTrue "PaymentMethod Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) pmCard).toOption == some (.json (Lean.toJson pmCard)))
  assertTrue "PaymentMethod Postgres decode json" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := PaymentMethod) (.json (Lean.toJson pmCard)) |>.toOption) == some pmCard)
  assertTrue "PaymentMethod Postgres decode mismatch" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := PaymentMethod) (.text "cash")).isOk == false)
  let pmSet : Std.HashSet PaymentMethod := Std.HashSet.ofList [pmCash, pmCard, pmCard]
  assertTrue "PaymentMethod HashSet" (pmSet.size == 2 && pmSet.contains pmCard)
  let expectedPmZod :=
    "z.discriminatedUnion(\"kind\", [z.object({\n  kind: z.literal(\"cash\"),\n}), z.object({\n  kind: z.literal(\"bankTransfer\"),\n  iban: z.string(),\n}), z.object({\n  kind: z.literal(\"card\"),\n  last4: z.string(),\n  brand: z.string(),\n})])"
  assertTrue "PaymentMethod Zod" (AppFrame.SDK.Zod.toZodString PaymentMethod == expectedPmZod)

  let pubEvt : PublicEvent := .renamed "Acme"
  assertJsonRoundtrip "PublicEvent" pubEvt
  assertTrue "PublicEvent Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := PublicEvent)).toOption.map (·.ddlType) == some "jsonb")
  assertTrue "PublicEvent Postgres encode" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) pubEvt).toOption == some (.json (Lean.toJson pubEvt)))
  assertTrue "PublicEvent Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := PublicEvent) (.json (Lean.toJson pubEvt)) |>.toOption) == some pubEvt)
  assertTrue "PublicEvent Zod" (AppFrame.SDK.Zod.toZodString PublicEvent == "z.discriminatedUnion(\"kind\", [z.object({\n  kind: z.literal(\"created\"),\n}), z.object({\n  kind: z.literal(\"renamed\"),\n  newName: z.string(),\n})])")

  let omittedCcJson := Lean.Json.mkObj [("kind", Lean.Json.str "email"), ("addr", Lean.Json.str "a@b.com")]
  assertTrue "ContactChannel omitted Option" ((Lean.fromJson? (α := ContactChannel) omittedCcJson |>.toOption) == some (.email ⟨"a@b.com"⟩ none))

@[test "Tag/constructor overrides and recursive payloads."]
public def testOverridesAndRecursive : IO Unit := do
  assertTrue "CustomSqlTag Postgres storage override" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := CustomSqlTag)).toOption.map (·.ddlType) == some "text")
  assertTrue "CustomSqlTag Postgres encode override" ((AppFrame.Sql.SqlColumn.encode (b := .postgres) (CustomSqlTag.alpha "xyz")).toOption == some (.text "alpha:xyz"))
  assertTrue "CustomSqlTag Postgres decode override" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := CustomSqlTag) (.text "alpha:xyz") |>.toOption) == some (CustomSqlTag.alpha "xyz"))
  assertTrue "CustomSqlTag Zod override" (AppFrame.SDK.Zod.toZodString CustomSqlTag == "z.string()")

  let customJsonVal : CustomJsonOverridden := .one "abc"
  assertTrue "CustomJsonOverridden encode picks up custom ToJson"
    ((AppFrame.Sql.SqlColumn.encode (b := .postgres) customJsonVal).toOption == some (.json (Lean.Json.str "one:abc")))
  assertTrue "CustomJsonOverridden decode picks up custom FromJson"
    ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := CustomJsonOverridden) (.json (Lean.Json.str "one:abc")) |>.toOption) == some customJsonVal)

  let recExpr : RecursiveExpr := .neg (.lit 42)
  assertTrue "RecursiveExpr json"
    (Lean.toJson recExpr == Lean.Json.mkObj [("kind", Lean.Json.str "neg"), ("inner", Lean.Json.mkObj [("kind", Lean.Json.str "lit"), ("n", Lean.toJson (42 : Int))])])
  assertJsonRoundtrip "RecursiveExpr" recExpr
  assertTrue "RecursiveExpr Postgres storage" ((AppFrame.Sql.SqlColumn.storage (b := .postgres) (α := RecursiveExpr)).toOption.map (·.ddlType) == some "jsonb")
  assertTrue "RecursiveExpr Postgres decode" ((AppFrame.Sql.SqlColumn.decode (b := .postgres) (α := RecursiveExpr) (.json (Lean.toJson recExpr)) |>.toOption) == some recExpr)
  assertTrue "RecursiveExpr Zod getter"
    ((AppFrame.SDK.Zod.toZodRefString RecursiveExpr).contains "get inner() { return RecursiveExprSchema; },")

@[test "Model and validation integration."]
public def testModelAndValidationIntegration : IO Unit := do
  let orderCols := (AppFrame.Sql.Table.schema (b := .postgres) (α := InductiveOrderModel)).columns
  assertTrue "InductiveOrderModel status col text" (orderCols.any fun c => c.name == "status" && c.storage.toOption.map (·.ddlType) == some "text")
  assertTrue "InductiveOrderModel payment col json" (orderCols.any fun c => c.name == "payment" && c.storage.toOption.map (·.ddlType) == some "jsonb")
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

end AppFrameTests.InductivePrimitives
