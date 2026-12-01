module

import AppFrame.Common
import ExampleBackend.InvoicingService
import AppFrame.UserService

open AppFrame

private def allSchemas : List Postgres.TableSchema :=
  UserService.postgresSchema ++ InvoicingService.postgresSchema

public def main (args : List String) : IO Unit := do
  match args with
  | ["--schema"] =>
    IO.println (Postgres.Ddl.emitSchema allSchemas)
  | [] | ["--help"] | ["-h"] =>
    IO.println "Usage: example-backend [--schema | --help]"
  | _ =>
    IO.eprintln "Unknown arguments. Use --help for usage."
    IO.Process.exit 1
