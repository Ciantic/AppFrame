module

import AppFrame
import AppFrame.HTTP
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer
import AppFrame.UserService
import AppFrame.UserService.Permissions
import ExampleBackend.InvoicingService
import ExampleBackend.Mockdata
import ExampleBackend.Router

open AppFrame

private def allSchemas : List Postgres.TableSchema :=
  UserService.postgresSchema ++ InvoicingService.postgresSchema

private def serve : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => FFI.PgtestServer.start
  SQLx.withPool url fun pool => do
    let ids ← ExampleBackend.Mockdata.setupDb pool

    let aliceId : UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000010" } }
    let bobId : UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000020" } }

    let pInvoice := UserService.Permission.of "invoice" "query"
    let pCustomer := UserService.Permission.of "customer" "query"
    let pInvoiceRow := UserService.Permission.of "invoicerow" "query"

    discard <| pool.execute
      "INSERT INTO \"users\" (\"id\", \"userName\") VALUES ($1, $2), ($3, $4)
       ON CONFLICT (\"id\") DO NOTHING"
      #[aliceId, "alice", bobId, "bob"]

    discard <| pool.execute
      "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\")
       VALUES ($1, $2, $3)
       ON CONFLICT (\"userId\", \"tenantId\") DO UPDATE SET \"permissions\" = EXCLUDED.\"permissions\""
      #[bobId, ids.tenantId, #[pInvoice, pCustomer, pInvoiceRow]]

    let alice : UserService.Permissions.Principal := {
      userId := aliceId
      userName := some "alice"
      permissions := #[pInvoice, pCustomer, pInvoiceRow]
    }
    let bob : UserService.Permissions.Principal := {
      userId := bobId
      userName := some "bob"
      permissions := #[]
    }
    let lookupUser : String → IO (Option UserService.Permissions.Principal)
      | "alice" => pure (some alice)
      | "bob" => pure (some bob)
      | _ => pure none

    let state : ExampleBackend.AppState := {
      tx := SQLx.TxNestable.fromPool pool
      auth := UserService.Permissions.devHeaderAuthenticator lookupUser
      checker := UserService.Permissions.membershipTenantChecker pool
    }

    let router ← ExampleBackend.buildRouter
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  curl http://{addr}/health"
    IO.println s!"  curl -H 'X-User: alice' 'http://{addr}/api/invoices'"
    IO.println s!"  curl -H 'X-User: bob' --get --data-urlencode 'q=\{\"filters\":\{\"tenantId\":\"{ids.tenantId}\"}}' 'http://{addr}/api/invoices'"
    IO.println s!"  curl -H 'X-User: alice' 'http://{addr}/api/customers'"
    IO.println s!"  curl -H 'X-User: alice' 'http://{addr}/api/invoice-rows'"

    let server := HTTP.Server.withState state
      |>.addEndpoints router.toEndpoints
    server.serve addr

public def main (args : List String) : IO Unit := do
  match args with
  | ["--schema"] =>
    IO.println (Postgres.Ddl.emitSchema allSchemas)
  | [] | ["--serve"] =>
    serve
  | ["--help"] | ["-h"] =>
    IO.println "Usage: example-backend [--serve | --schema | --help]"
  | _ =>
    IO.eprintln "Unknown arguments. Use --help for usage."
    IO.Process.exit 1
