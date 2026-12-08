module

public import AppFrame
public import AppFrame.Repository.Queryable.HTTP
public import AppFrame.Repository.Queryable.Permissions
public import AppFrame.Repository.Insertable.HTTP
public import AppFrame.Repository.Insertable.Permissions
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models
public import ExampleBackend.InvoicingService.Operations

open AppFrame

namespace InvoicingService

public def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Seller,
  Postgres.Table.schema Customer,
  Postgres.Table.schema Invoice,
  Postgres.Table.schema InvoiceRow,
  Postgres.Table.schema InvoiceSent,
  Postgres.Table.schema InvoiceRowSent,
  Postgres.Table.schema Translation
]

-- Add each `DbQueryable` model whose `Query` is decoded via `Lean.fromJson?`.
deriving instance Repository.Queryable.HasQueryGraph for Invoice, Customer, InvoiceRow, CustomerInvoiceSummary

-- Define HTTP query routes for the models
query_route Invoice "/api/invoices"
query_route Customer "/api/customers"
query_route InvoiceRow "/api/invoice-rows"
query_route CustomerInvoiceSummary "/api/customer-invoice-summaries"
query_route Translation "/api/translations"

-- Define HTTP insert routes for the models
insert_route Invoice "/api/invoices"
insert_route Customer "/api/customers"
insert_route InvoiceRow "/api/invoice-rows"
insert_route Translation "/api/translations"

end InvoicingService
