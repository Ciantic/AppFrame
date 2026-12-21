module

public import AppFrame.Database
public import AppFrame.Postgres
public import ExampleBackend.InvoicingService.Models

open AppFrame

namespace InvoicingService

public opaque schema : ServiceSchema := .of [
  .table (b := .postgres) Seller,
  .table (b := .postgres) Customer,
  .table (b := .postgres) Invoice,
  .table (b := .postgres) InvoiceRow,
  .table (b := .postgres) InvoiceSent,
  .table (b := .postgres) InvoiceRowSent,
  .table (b := .postgres) Translation,
  .subquery (b := .postgres) CustomerInvoiceSummary
]

public abbrev InvoiceDb := DbFor schema .postgres

end InvoicingService
