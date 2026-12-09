module

public import AppFrame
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

end InvoicingService
