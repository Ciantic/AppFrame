module

public import AppFrame.Database
public import AppFrame.Postgres
public import ExampleBackend.InvoicingService.Models

open AppFrame

namespace InvoicingService

public opaque schema : ServiceSchema .postgres := .of [
  .table Seller,
  .table Customer,
  .table Invoice,
  .table InvoiceRow,
  .table InvoiceSent,
  .table InvoiceRowSent,
  .table Translation,
  .subquery CustomerInvoiceSummary
]

public abbrev InvoiceDb := DbFor schema

end InvoicingService
