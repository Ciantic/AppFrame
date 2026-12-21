module

import AppFrame.Planning
import ExampleBackend.Database
import ExampleBackend.InvoicingService
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Postgres

open AppFrame
open AppFrameTests.Harness

private def testTableSchemasAndDdl : IO Unit := do
  let customerSchema := AppFrame.Sql.Table.schema (b := .postgres) InvoicingService.Customer
  assertTrue "InvoicingService.Customer Table"
    (customerSchema.name == "customers" &&
     customerSchema.writeGuards == ["tenantId"] &&
     customerSchema.uniqueConstraints == [["tenantId", "id"]])

  let invoiceSchema := AppFrame.Sql.Table.schema (b := .postgres) InvoicingService.Invoice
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

  let rowSchema := AppFrame.Sql.Table.schema (b := .postgres) InvoicingService.InvoiceRow
  let hasTenantScopedInvoiceFk := rowSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "invoiceId"] &&
    fk.refTable == "invoices" &&
    fk.refColumns == ["tenantId", "id"] &&
    fk.onDelete == .cascade
  assertTrue "InvoicingService.InvoiceRow Table"
    (rowSchema.name == "invoice_rows" && hasTenantScopedInvoiceFk)

  let invoiceDdl ← match AppFrame.Postgres.Ddl.emitCreateTable invoiceSchema with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"DDL error: {err}"
  assertTrue "Postgres.Ddl Invoice"
    (invoiceDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoices\"" &&
     invoiceDdl.contains "\"id\" uuid NOT NULL DEFAULT uuidv7()" &&
     invoiceDdl.contains "FOREIGN KEY (\"tenantId\", \"customerId\") REFERENCES \"public\".\"customers\" (\"tenantId\", \"id\")" &&
     invoiceDdl.contains "CREATE INDEX IF NOT EXISTS \"ix_invoices_tenantId_customerId\"")

  let sentSchema := AppFrame.Sql.Table.schema (b := .postgres) InvoicingService.InvoiceSent
  let sentDdl ← match AppFrame.Postgres.Ddl.emitCreateTable sentSchema with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"DDL error: {err}"
  assertTrue "Postgres.Ddl InvoiceSent"
    (sentDdl.contains "CREATE TABLE IF NOT EXISTS \"public\".\"invoice_sents\"" &&
     sentSchema.foreignKeys.length == 4)

  let rowSentSchema := AppFrame.Sql.Table.schema (b := .postgres) InvoicingService.InvoiceRowSent
  let hasRowSentCascadeFk := rowSentSchema.foreignKeys.any fun fk =>
    fk.columns == ["tenantId", "invoiceSentId"] &&
    fk.refTable == "invoice_sents" &&
    fk.refColumns == ["tenantId", "id"] &&
    fk.onDelete == .cascade
  assertTrue "InvoicingService.InvoiceRowSent Table"
    (rowSentSchema.name == "invoice_row_sents" &&
     rowSentSchema.foreignKeys.length == 2 &&
     hasRowSentCascadeFk)

private def testBusinessSchema : IO Unit := do
  let tables ← IO.ofExcept (Database.tables BusinessDb)
  let expected ← IO.ofExcept (Planning.emitSchema .postgres ((UserService.schema .postgres).tables ++ InvoicingService.schema.tables))
  let ddl ← IO.ofExcept (Planning.emitSchema (Database.dialect BusinessDb) tables)
  assertEq "combined service DDL" ddl expected
  assertTrue "invoicing requires tenants"
    (Database.tables (Database `isolated .postgres [InvoicingService.schema])).toOption.isNone

private def testSchemaObjects : IO Unit := do
  let summary := SchemaObject.subquery (b := .postgres) InvoicingService.CustomerInvoiceSummary
  let validate := fun (objects : List SchemaObject) =>
    (ServiceSchema.of objects).validate (slot := `example) (defaultSchema := some "public")
  assertEq "only tables contribute DDL" InvoicingService.schema.tables.length 7
  assertTrue "missing subquery dependency" (validate [summary]).toOption.isNone
  assertTrue "table declared as subquery"
    (validate [.subquery (b := .postgres) InvoicingService.Invoice]).toOption.isNone
  let business ← IO.ofExcept (Database.schema BusinessDb)
  assertTrue "duplicate subquery" (validate (business.objects ++ [summary])).toOption.isNone

public def suite : TestSuite := {
  name := "InvoicingService.Postgres"
  cases := [
    { name := "tableSchemasAndDdl", run := testTableSchemasAndDdl },
    { name := "businessSchema", run := testBusinessSchema },
    { name := "schemaObjects", run := testSchemaObjects }
  ]
}

end ExampleBackend.InvoicingServiceTests.Postgres
