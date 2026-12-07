module

public import AppFrame
public import AppFrame.Query.HTTP
public import AppFrame.Query.Permissions
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models
public import ExampleBackend.InvoicingService.Operations.sendInvoices

open AppFrame

namespace InvoicingService

public def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Seller,
  Postgres.Table.schema Customer,
  Postgres.Table.schema Invoice,
  Postgres.Table.schema InvoiceRow,
  Postgres.Table.schema InvoiceSent,
  Postgres.Table.schema InvoiceRowSent
]

-- Add each `DbQueryable` model whose `Query` is decoded via `Lean.fromJson?`.
deriving instance Query.HasQueryGraph for Invoice, Customer, InvoiceRow

-- Define HTTP query routes for the models
query_route Invoice "/api/invoices"
query_route Customer "/api/customers"
query_route InvoiceRow "/api/invoice-rows"

end InvoicingService
