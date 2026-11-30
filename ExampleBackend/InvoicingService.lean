import AppFrame.Common
import ExampleBackend.InvoicingService.Primitives
import ExampleBackend.InvoicingService.Models

namespace InvoicingService

def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Seller,
  Postgres.Table.schema Customer,
  Postgres.Table.schema Invoice,
  Postgres.Table.schema InvoiceRow,
  Postgres.Table.schema InvoiceSent,
  Postgres.Table.schema InvoiceRowSent
]

end InvoicingService
