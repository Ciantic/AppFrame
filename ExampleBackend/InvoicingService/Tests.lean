module

import ExampleBackend.InvoicingService

open AppFrame

private def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match x |> Lean.toJson |> Lean.fromJson? with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

public def main : IO Unit := do
  let money : InvoicingService.Money := { amount := 12550 }
  let taxRate : InvoicingService.TaxRate := { value := 0.255 }
  if money != { amount := 12550 } || taxRate != { value := 0.255 } then
    throw <| IO.userError "FAIL [InvoicingService primitives]"
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let tenantId : UserService.TenantId := { value := { value := "01950000-0000-7000-8000-000000000001" } }
  let sellerId : InvoicingService.SellerId := { value := { value := "01950000-0000-7000-8000-000000000002" } }
  let seller : InvoicingService.Seller := {
    id := sellerId
    tenantId := tenantId
    name := "Seller Oy"
    businessId := "1234567-8"
    language := some { value := "fi" }
    createdAt := { value := ts }
    updatedAt := { value := ts }
  }
  let customerId : InvoicingService.CustomerId := { value := { value := "01950000-0000-7000-8000-000000000003" } }
  let customer : InvoicingService.Customer := {
    id := customerId
    tenantId := tenantId
    name := "Customer Oy"
    email := { value := "ap@customer.example" }
    address := "Main St 1"
    businessId := "7654321-0"
    createdAt := { value := ts }
    updatedAt := { value := ts }
  }
  let invoiceId : InvoicingService.InvoiceId := { value := { value := "01950000-0000-7000-8000-000000000004" } }
  let invoice : InvoicingService.Invoice := {
    id := invoiceId
    tenantId := tenantId
    number := some "INV001"
    customerId := some customerId
    sellerId := some sellerId
    createdAt := { value := ts }
    updatedAt := { value := ts }
  }
  let row : InvoicingService.InvoiceRow := {
    id := { value := { value := "01950000-0000-7000-8000-000000000005" } }
    tenantId := tenantId
    invoiceId := invoiceId
    description := some "Consulting"
    quantity := some 2.0
    unit := some "h"
    unitPrice := some money
    taxRate := some taxRate
    createdAt := { value := ts }
    updatedAt := { value := ts }
  }
  let sentId : InvoicingService.InvoiceSentId := { value := { value := "01950000-0000-7000-8000-000000000006" } }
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
    language := { value := "fi" }
    issueDate := ts
    dueDate := ts
    notes := ""
    netAmount := money
    taxAmount := { amount := 3200 }
    totalAmount := { amount := 15750 }
  }
  let rowSent : InvoicingService.InvoiceRowSent := {
    id := { value := { value := "01950000-0000-7000-8000-000000000007" } }
    tenantId := tenantId
    invoiceSentId := sentId
    description := "Consulting"
    quantity := 2.0
    unit := "h"
    unitPrice := money
    taxRate := taxRate
  }
  if seller.version != { value := 0 } || customer.version != { value := 0 } ||
     invoice.version != { value := 0 } || row.version != { value := 0 } ||
     sent.number != "INV001" || rowSent.quantity != 2.0 then
    throw <| IO.userError "FAIL [InvoicingService models]"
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
  if invoiceWithDetails.included.2.length != 1 || customerWithInvoices.included.length != 1 then
    throw <| IO.userError "FAIL [InvoicingService relations]"
  if Lean.toJson sellerId != Lean.Json.str "01950000-0000-7000-8000-000000000002" ||
     Lean.toJson money != Lean.Json.str "12550" then
    throw <| IO.userError "FAIL [InvoicingService transparent JSON]"
  assertJsonRoundtrip "InvoicingService.Money" money
  let bigMoney : InvoicingService.Money := { amount := 9007199254740993 }
  if Lean.toJson bigMoney != Lean.Json.str "9007199254740993" then
    throw <| IO.userError "FAIL [InvoicingService.Money large bigint JSON]"
  assertJsonRoundtrip "InvoicingService.Money large" bigMoney
  if (Lean.fromJson? (α := InvoicingService.Money) (Lean.Json.str "12.5")).isOk ||
     (Lean.fromJson? (α := InvoicingService.Money) (Lean.Json.str "")).isOk ||
     (Lean.fromJson? (α := InvoicingService.Money) (Lean.toJson (12550 : Int))).isOk then
    throw <| IO.userError "FAIL [InvoicingService.Money rejects invalid JSON]"
  assertJsonRoundtrip "InvoicingService.TaxRate" taxRate
  assertJsonRoundtrip "InvoicingService.Seller" seller
  assertJsonRoundtrip "InvoicingService.Customer" customer
  assertJsonRoundtrip "InvoicingService.Invoice" invoice
  assertJsonRoundtrip "InvoicingService.InvoiceRow" row
  assertJsonRoundtrip "InvoicingService.InvoiceSent" sent
  assertJsonRoundtrip "InvoicingService.InvoiceRowSent" rowSent
  let customerSchema := Postgres.Table.schema InvoicingService.Customer
  if customerSchema.name != "customers" ||
     customerSchema.ownerTenantColumn != some "tenantId" ||
     customerSchema.uniqueConstraints != [["tenantId", "id"]] then
    throw <| IO.userError "FAIL [InvoicingService.Customer Postgres.Table]"
  let invoiceSchema := Postgres.Table.schema InvoicingService.Invoice
  let hasTenantScopedCustomerFk := invoiceSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "customerId"] &&
    fk.refTable == "customers" &&
    fk.refColumns == ["tenantId", "id"]
  let hasTenantFk := invoiceSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId"] &&
    fk.refTable == "tenants" &&
    fk.refColumns == ["id"]
  if invoiceSchema.name != "invoices" || !hasTenantScopedCustomerFk || !hasTenantFk then
    throw <| IO.userError "FAIL [InvoicingService.Invoice Postgres.Table]"
  let rowSchema := Postgres.Table.schema InvoicingService.InvoiceRow
  let hasTenantScopedInvoiceFk := rowSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "invoiceId"] &&
    fk.refTable == "invoices" &&
    fk.refColumns == ["tenantId", "id"]
  if rowSchema.name != "invoice_rows" || !hasTenantScopedInvoiceFk then
    throw <| IO.userError "FAIL [InvoicingService.InvoiceRow Postgres.Table]"
  let invoiceDdl := Postgres.Ddl.emitCreateTable invoiceSchema
  if !invoiceDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoices\"" ||
     !invoiceDdl.contains "\"id\" uuid NOT NULL DEFAULT uuidv7()" ||
     !invoiceDdl.contains "FOREIGN KEY (\"tenantId\", \"customerId\") REFERENCES \"public\".\"customers\" (\"tenantId\", \"id\")" ||
     !invoiceDdl.contains "CREATE INDEX IF NOT EXISTS \"ix_invoices_customerId\"" then
    throw <| IO.userError s!"FAIL [Postgres.Ddl Invoice]:\n{invoiceDdl}"
  let sentDdl :=
    Postgres.Table.schema InvoicingService.InvoiceSent
      |> Postgres.Ddl.emitCreateTable
  if !sentDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoice_sents\"" then
    throw <| IO.userError s!"FAIL [Postgres.Ddl InvoiceSent]:\n{sentDdl}"

  if !(Validation.validate sent).isOk then
    throw <| IO.userError "FAIL [InvoiceSent valid]"
  let laterTs := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 86400
  let invalidSent : InvoicingService.InvoiceSent := {
    sent with
      customerEmail := { value := "not-an-email" }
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

  let expectedMoneyZod :=
    "z.codec(z.string().regex(new RegExp(\"^-?[0-9]+$\")), z.bigint().min(-9223372036854775808n).max(9223372036854775807n), { decode: (v) => BigInt(v), encode: (v) => v.toString() }).brand<\"Money\">()"
  if AppFrame.Zod.toZodString InvoicingService.InvoiceId != "z.uuid().brand<\"InvoiceId\">()" ||
     AppFrame.Zod.toZodString InvoicingService.Money != expectedMoneyZod ||
     AppFrame.Zod.toZodString InvoicingService.TaxRate != "z.number().min(0).brand<\"TaxRate\">()" then
    throw <| IO.userError "FAIL [InvoicingService ZodSchema primitives]"
  if !(AppFrame.Zod.schemaOf InvoicingService.Money |>.usesCodec) ||
     !(AppFrame.Zod.schemaOf InvoicingService.Invoice |>.usesCodec) then
    throw <| IO.userError "FAIL [InvoicingService usesCodec]"
  let invoiceRef := AppFrame.Zod.toZodRefString InvoicingService.Invoice
  if !invoiceRef.contains "id: InvoiceIdSchema," ||
     !invoiceRef.contains "tenantId: TenantIdSchema," ||
     !invoiceRef.contains "customerId: z.exactOptional(CustomerIdSchema)," ||
     !invoiceRef.contains "deletedAt: DeletedAtSchema," then
    throw <| IO.userError s!"FAIL [InvoicingService.Invoice ZodSchema]:\n{invoiceRef}"
  if !(Validation.validate ({ amount := 1250 } : InvoicingService.Money)).isOk ||
     !(Validation.validate ({ value := 0.255 } : InvoicingService.TaxRate)).isOk ||
     (Validation.validate ({ value := -0.1 } : InvoicingService.TaxRate)).isOk ||
     !(Validation.validate invoice.id).isOk ||
     (Validation.validate ({ value := { value := "bad" } } : InvoicingService.InvoiceId)).isOk then
    throw <| IO.userError "FAIL [InvoicingService Validatable primitives]"

  IO.println "InvoicingService tests passed."
