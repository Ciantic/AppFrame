module

public import AppFrame.Database
public import AppFrame.Postgres.Target
public import ExampleBackend.InvoicingService.Models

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

public inductive Schema

public instance : ServiceSchema Schema where
  tables := InvoicingService.tables
  subqueries := [((Repository.Queryable.Queryable.source CustomerInvoiceSummary).name,
    [Sql.Table.schema Invoice])]

public abbrev InvoiceDb := DbFor Schema .postgres

end InvoicingService
