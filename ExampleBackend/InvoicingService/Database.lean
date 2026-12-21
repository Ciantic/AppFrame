module

public import AppFrame.Database
public import AppFrame.Postgres.Target
public import ExampleBackend.InvoicingService.Models

open AppFrame

namespace InvoicingService

public opaque schema : ServiceSchema := .of [
  .table Seller,
  .table Customer,
  .table Invoice,
  .table InvoiceRow,
  .table InvoiceSent,
  .table InvoiceRowSent,
  .table Translation,
  .subquery CustomerInvoiceSummary (reads := [Invoice])
]

public abbrev InvoiceDb := DbFor schema .postgres

end InvoicingService
