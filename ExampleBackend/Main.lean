import AppFrame.Common
import ExampleBackend.InvoicingService
import AppFrame.UserService

private def allSchemas : List Postgres.TableSchema := [
  Postgres.Table.schema UserService.Tenant,
  Postgres.Table.schema UserService.User,
  Postgres.Table.schema UserService.Role,
  Postgres.Table.schema UserService.Membership,
  Postgres.Table.schema UserService.UserSession,
  Postgres.Table.schema InvoicingService.Seller,
  Postgres.Table.schema InvoicingService.Customer,
  Postgres.Table.schema InvoicingService.Invoice,
  Postgres.Table.schema InvoicingService.InvoiceRow,
  Postgres.Table.schema InvoicingService.InvoiceSent,
  Postgres.Table.schema InvoicingService.InvoiceRowSent
]

def main (args : List String) : IO Unit := do
  match args with
  | ["--schema"] =>
    IO.println (Postgres.Ddl.emitSchema allSchemas)
  | [] | ["--help"] | ["-h"] =>
    IO.println "Usage: example-backend [--schema | --help]"
  | _ =>
    IO.eprintln "Unknown arguments. Use --help for usage."
    IO.Process.exit 1
