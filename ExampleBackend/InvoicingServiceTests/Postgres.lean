module

import ExampleBackend.InvoicingService
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Postgres

open AppFrame
open AppFrameTests.Harness

private def testTableSchemasAndDdl : IO Unit := do
  let customerSchema := AppFrame.Postgres.Table.schema InvoicingService.Customer
  assertTrue "InvoicingService.Customer Table"
    (customerSchema.name == "customers" &&
     customerSchema.ownerTenantColumn == some "tenantId" &&
     customerSchema.uniqueConstraints == [["tenantId", "id"]])

  let invoiceSchema := AppFrame.Postgres.Table.schema InvoicingService.Invoice
  let hasTenantScopedCustomerFk := invoiceSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "customerId"] &&
    fk.refTable == "customers" &&
    fk.refColumns == ["tenantId", "id"]
  let hasTenantFk := invoiceSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId"] &&
    fk.refTable == "tenants" &&
    fk.refColumns == ["id"]
  assertTrue "InvoicingService.Invoice Table"
    (invoiceSchema.name == "invoices" && hasTenantScopedCustomerFk && hasTenantFk)

  let rowSchema := AppFrame.Postgres.Table.schema InvoicingService.InvoiceRow
  let hasTenantScopedInvoiceFk := rowSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "invoiceId"] &&
    fk.refTable == "invoices" &&
    fk.refColumns == ["tenantId", "id"]
  assertTrue "InvoicingService.InvoiceRow Table"
    (rowSchema.name == "invoice_rows" && hasTenantScopedInvoiceFk)

  let invoiceDdl := AppFrame.Postgres.Ddl.emitCreateTable invoiceSchema
  assertTrue "Postgres.Ddl Invoice"
    (invoiceDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoices\"" &&
     invoiceDdl.contains "\"id\" uuid NOT NULL DEFAULT uuidv7()" &&
     invoiceDdl.contains "FOREIGN KEY (\"tenantId\", \"customerId\") REFERENCES \"public\".\"customers\" (\"tenantId\", \"id\")" &&
     invoiceDdl.contains "CREATE INDEX IF NOT EXISTS \"ix_invoices_customerId\"")

  let sentDdl :=
    AppFrame.Postgres.Table.schema InvoicingService.InvoiceSent
      |> AppFrame.Postgres.Ddl.emitCreateTable
  assertTrue "Postgres.Ddl InvoiceSent"
    (sentDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoice_sents\"")

public def suite : TestSuite := {
  name := "InvoicingService.Postgres"
  cases := [
    { name := "tableSchemasAndDdl", run := testTableSchemasAndDdl }
  ]
}

end ExampleBackend.InvoicingServiceTests.Postgres
