module

public import AppFrame
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models
public import ExampleBackend.InvoicingService.Operations

open AppFrame

namespace InvoicingService

public def tables : List Sql.TableSchema := [
  Sql.Table.schema Seller,
  Sql.Table.schema Customer,
  Sql.Table.schema Invoice,
  Sql.Table.schema InvoiceRow,
  Sql.Table.schema InvoiceSent,
  Sql.Table.schema InvoiceRowSent,
  Sql.Table.schema Translation
]

-- Add each `DbQueryable` model whose `Query` is decoded via `Lean.fromJson?`.
deriving instance Repository.Queryable.HasQueryGraph for Invoice, Customer, InvoiceRow, CustomerInvoiceSummary

end InvoicingService
