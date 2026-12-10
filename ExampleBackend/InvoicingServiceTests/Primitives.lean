module

import ExampleBackend.InvoicingService
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Primitives

open AppFrame
open AppFrameTests.Harness

private def testMoneyAndTaxRate : IO Unit := do
  let money : InvoicingService.Money := ⟨12550⟩
  let taxRate : InvoicingService.TaxRate := ⟨0.255⟩
  assertTrue "InvoicingService primitives" (money == ⟨12550⟩ && taxRate == ⟨0.255⟩)

  let sellerId : InvoicingService.SellerId := ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩
  assertTrue "transparent JSON"
    (Lean.toJson sellerId == Lean.Json.str "01950000-0000-7000-8000-000000000002" &&
     Lean.toJson money == Lean.Json.str "12550")
  assertJsonRoundtrip "InvoicingService.Money" money

  let bigMoney : InvoicingService.Money := ⟨9007199254740993⟩
  assertEq "InvoicingService.Money large bigint JSON" (Lean.toJson bigMoney).compress "\"9007199254740993\""
  assertJsonRoundtrip "InvoicingService.Money large" bigMoney

  assertTrue "Money rejects decimal" (!(Lean.fromJson? (α := InvoicingService.Money) (Lean.Json.str "12.5")).isOk)
  assertTrue "Money rejects empty" (!(Lean.fromJson? (α := InvoicingService.Money) (Lean.Json.str "")).isOk)
  assertTrue "Money rejects number" (!(Lean.fromJson? (α := InvoicingService.Money) (Lean.toJson (12550 : Int))).isOk)
  assertJsonRoundtrip "InvoicingService.TaxRate" taxRate

private def testZodAndValidation : IO Unit := do
  let expectedMoneyZod :=
    "z.codec(z.string().regex(new RegExp(\"^-?[0-9]+$\")), z.bigint().min(-9223372036854775808n).max(9223372036854775807n), { decode: (v) => BigInt(v), encode: (v) => v.toString() }).brand<\"Money\">()"
  assertEq "InvoiceId Zod" (AppFrame.SDK.Zod.toZodString InvoicingService.InvoiceId) "z.uuidv7().brand<\"InvoiceId\">()"
  assertEq "Money Zod" (AppFrame.SDK.Zod.toZodString InvoicingService.Money) expectedMoneyZod
  assertEq "TaxRate Zod" (AppFrame.SDK.Zod.toZodString InvoicingService.TaxRate) "z.number().min(0).brand<\"TaxRate\">()"
  assertTrue "Money usesCodec" (AppFrame.SDK.Zod.usesCodec (AppFrame.Schema.schemaOf InvoicingService.Money))

  let invoiceId : InvoicingService.InvoiceId := ⟨⟨"01950000-0000-7000-8000-000000000004"⟩⟩
  assertTrue "Money valid" ((Validation.validate (⟨1250⟩ : InvoicingService.Money)).isOk)
  assertTrue "TaxRate valid" ((Validation.validate (⟨0.255⟩ : InvoicingService.TaxRate)).isOk)
  assertTrue "TaxRate negative invalid" (!(Validation.validate (⟨-0.1⟩ : InvoicingService.TaxRate)).isOk)
  assertTrue "InvoiceId valid" ((Validation.validate invoiceId).isOk)
  assertTrue "InvoiceId bad invalid" (!(Validation.validate (⟨⟨"bad"⟩⟩ : InvoicingService.InvoiceId)).isOk)

public def suite : TestSuite := {
  name := "InvoicingService.Primitives"
  cases := [
    { name := "moneyAndTaxRate", run := testMoneyAndTaxRate },
    { name := "zodAndValidation", run := testZodAndValidation }
  ]
}

end ExampleBackend.InvoicingServiceTests.Primitives
