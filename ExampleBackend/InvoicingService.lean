module

public import AppFrame
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models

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

derive_query_graph Invoice
derive_query_graph Customer

end InvoicingService
