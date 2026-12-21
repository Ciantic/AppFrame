module

import ExampleBackend.InvoicingService
import AppFrame.Postgres
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Models

open AppFrame
open AppFrameTests.Harness

private def testModelsRelationsAndJson : IO Unit := do
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let tenantId : UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let sellerId : InvoicingService.SellerId := ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩
  let seller : InvoicingService.Seller := {
    id := sellerId
    tenantId := tenantId
    name := "Seller Oy"
    businessId := "1234567-8"
    language := some ⟨"fi"⟩
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  let customerId : InvoicingService.CustomerId := ⟨⟨"01950000-0000-7000-8000-000000000003"⟩⟩
  let customer : InvoicingService.Customer := {
    id := customerId
    tenantId := tenantId
    name := "Customer Oy"
    email := ⟨"ap@customer.example"⟩
    address := "Main St 1"
    businessId := "7654321-0"
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  let invoiceId : InvoicingService.InvoiceId := ⟨⟨"01950000-0000-7000-8000-000000000004"⟩⟩
  let invoice : InvoicingService.Invoice := {
    id := invoiceId
    tenantId := tenantId
    number := some "INV001"
    customerId := some customerId
    sellerId := some sellerId
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  let money : InvoicingService.Money := ⟨12550⟩
  let taxRate : InvoicingService.TaxRate := ⟨0.255⟩
  let row : InvoicingService.InvoiceRow := {
    id := ⟨⟨"01950000-0000-7000-8000-000000000005"⟩⟩
    tenantId := tenantId
    invoiceId := invoiceId
    description := some "Consulting"
    quantity := some 2.0
    unit := some "h"
    unitPrice := some money
    taxRate := some taxRate
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  let sentId : InvoicingService.InvoiceSentId := ⟨⟨"01950000-0000-7000-8000-000000000006"⟩⟩
  let sent : InvoicingService.InvoiceSent := {
    id := sentId
    tenantId := tenantId
    invoiceId := invoiceId
    sentAt := ts
    number := "INV001"
    customerId := some customerId
    customerName := customer.name
    customerEmail := customer.email
    customerAddress := customer.address
    customerBusinessId := customer.businessId
    sellerId := some sellerId
    sellerName := seller.name
    sellerBusinessId := seller.businessId
    language := ⟨"fi"⟩
    issueDate := ts
    dueDate := ts
    notes := ""
    netAmount := money
    taxAmount := ⟨3200⟩
    totalAmount := ⟨15750⟩
  }
  let rowSent : InvoicingService.InvoiceRowSent := {
    id := ⟨⟨"01950000-0000-7000-8000-000000000007"⟩⟩
    tenantId := tenantId
    invoiceSentId := sentId
    description := "Consulting"
    quantity := 2.0
    unit := "h"
    unitPrice := money
    taxRate := taxRate
  }

  assertTrue "InvoicingService models"
    (seller.version == ⟨0⟩ && customer.version == ⟨0⟩ &&
     invoice.version == ⟨0⟩ && row.version == ⟨0⟩ &&
     sent.number == "INV001" && rowSent.quantity == 2.0)

  let invoiceWithDetails : Relations.WithIncludes InvoicingService.Invoice
      [⟨InvoicingService.Invoice.customerRel⟩, ⟨InvoicingService.Invoice.rowsRel⟩] := {
    entity := invoice
    included := (some customer, [row])
  }
  let customerWithInvoices : Relations.WithIncludes InvoicingService.Customer
      [⟨InvoicingService.Customer.invoicesRel⟩] := {
    entity := customer
    included := [invoice]
  }
  assertTrue "InvoicingService relations"
    (invoiceWithDetails.included.2.length == 1 && customerWithInvoices.included.length == 1)

  assertJsonRoundtrip "InvoicingService.Seller" seller
  assertJsonRoundtrip "InvoicingService.Customer" customer
  assertJsonRoundtrip "InvoicingService.Invoice" invoice
  assertJsonRoundtrip "InvoicingService.InvoiceRow" row
  assertJsonRoundtrip "InvoicingService.InvoiceSent" sent
  assertJsonRoundtrip "InvoicingService.InvoiceRowSent" rowSent

  assertTrue "Invoice usesCodec" (AppFrame.SDK.Zod.usesCodec (AppFrame.Schema.schemaOf InvoicingService.Invoice))
  let invoiceRef := AppFrame.SDK.Zod.toZodRefString InvoicingService.Invoice
  assertTrue "Invoice Zod ref"
    (invoiceRef.contains "id: InvoiceIdSchema," &&
     invoiceRef.contains "tenantId: TenantIdSchema," &&
     invoiceRef.contains "customerId: z.exactOptional(CustomerIdSchema)," &&
     invoiceRef.contains "deletedAt: DeletedAtSchema,")

private def testInvoiceSentValidation : IO Unit := do
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let tenantId : UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let sellerId : InvoicingService.SellerId := ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩
  let customerId : InvoicingService.CustomerId := ⟨⟨"01950000-0000-7000-8000-000000000003"⟩⟩
  let invoiceId : InvoicingService.InvoiceId := ⟨⟨"01950000-0000-7000-8000-000000000004"⟩⟩
  let sentId : InvoicingService.InvoiceSentId := ⟨⟨"01950000-0000-7000-8000-000000000006"⟩⟩
  let money : InvoicingService.Money := ⟨12550⟩
  let sent : InvoicingService.InvoiceSent := {
    id := sentId
    tenantId := tenantId
    invoiceId := invoiceId
    sentAt := ts
    number := "INV001"
    customerId := some customerId
    customerName := "Customer Oy"
    customerEmail := ⟨"ap@customer.example"⟩
    customerAddress := "Main St 1"
    customerBusinessId := "7654321-0"
    sellerId := some sellerId
    sellerName := "Seller Oy"
    sellerBusinessId := "1234567-8"
    language := ⟨"fi"⟩
    issueDate := ts
    dueDate := ts
    notes := ""
    netAmount := money
    taxAmount := ⟨3200⟩
    totalAmount := ⟨15750⟩
  }
  assertTrue "InvoiceSent valid" ((Validation.validate sent).isOk)

  let laterTs := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 86400
  let invalidSent : InvoicingService.InvoiceSent := {
    sent with
      customerEmail := ⟨"not-an-email"⟩
      issueDate := laterTs
      dueDate := ts
  }
  match Validation.validate invalidSent with
  | .ok _ => throw <| IO.userError "FAIL [InvoiceSent invalid]: expected errors"
  | .errors errs =>
    if errs.size != 2 ||
       errs[0]!.field != some "customerEmail" || errs[0]!.code != "invalid_email" ||
       errs[1]!.field != some "dueDate" || errs[1]!.code != "invalid_due_date" then
      throw <| IO.userError s!"FAIL [InvoiceSent invalid]: unexpected errors: {repr errs}"

set_option synthInstance.maxSize 256 in
private def testInvoiceQueryJsonRoundTrip : IO Unit := do
  let tenantId : UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let c := InvoicingService.Invoice.cols
  let rc := InvoicingService.InvoiceRow.cols
  let q :=
    InvoicingService.Invoice.query
      |>.select [
        InvoicingService.Invoice.Field.id,
        InvoicingService.Invoice.Field.number,
        InvoicingService.Invoice.Field.totalAmount
      ]
      |>.filters [
        c.tenantId.eq tenantId,
        c.deletedAt.isNull,
        AppFrame.Repository.Queryable.Filter.or [
          c.totalAmount.between { amount := 100 } { amount := 500 },
          c.number.iLike "%VIP%"
        ]
      ]
      |>.includeMany InvoicingService.Invoice.rowsRel (
        InvoicingService.InvoiceRow.query
          |>.select [
            InvoicingService.InvoiceRow.Field.id,
            InvoicingService.InvoiceRow.Field.description,
            InvoicingService.InvoiceRow.Field.quantity,
            InvoicingService.InvoiceRow.Field.totalAmount
          ]
          |>.filter (rc.totalAmount.gt { amount := 0 })
          |>.orderBy [rc.totalAmount.desc]
          |>.limit 5
      )
      |>.orderBy [c.totalAmount.desc]
      |>.limit 20
  let json := Lean.toJson q
  let parsed : AppFrame.Repository.Queryable.Query InvoicingService.Invoice ← match AppFrame.Repository.Queryable.Query.fromJson? .postgres json (graph := AppFrame.Repository.Queryable.HasQueryGraph.graph (b := .postgres) InvoicingService.Invoice) with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"Lean.fromJson? failed: {e}\njson: {json.pretty}"
  assertTrue "Invoice query JSON round-trip is idempotent" (parsed.toJson == json)

public def suite : TestSuite := {
  name := "InvoicingService.Models"
  cases := [
    { name := "modelsRelationsAndJson", run := testModelsRelationsAndJson },
    { name := "invoiceSentValidation", run := testInvoiceSentValidation },
    { name := "invoiceQueryJsonRoundTrip", run := testInvoiceQueryJsonRoundTrip }
  ]
}

end ExampleBackend.InvoicingServiceTests.Models
