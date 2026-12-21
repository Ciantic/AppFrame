module

public import AppFrame
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Database
public import ExampleBackend.InvoicingService.Operations

open AppFrame

namespace InvoicingService

-- Add each `DbQueryable` model whose `Query` is decoded via `Lean.fromJson?`.
deriving instance Repository.Queryable.HasQueryGraph for Invoice, Customer, InvoiceRow, CustomerInvoiceSummary

end InvoicingService
