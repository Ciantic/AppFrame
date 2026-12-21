module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.Db
import AppFrame.Postgres
public import AppFrame.Batching
public import AppFrame.Repository.Api
public import AppFrame.UserService
public import AppFrame.UserService.Permissions
public import ExampleBackend.InvoicingService.Operations
public import ExampleBackend.InvoicingService

open AppFrame

namespace ExampleBackend

open InvoicingService
open InvoicingService.Operations
open AppFrame.Repository.Api (queryRoute insertRoute patchRoute mergeRoute deleteRoute)

public structure AppState where
  db : AppFrame.Db
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.PermissionChecker
  deriving State.Stateful

@[http_route text get "/health", not_batchable]
public def health : String :=
  "ok"



public def buildRouter : IO (Api.Router AppState) := do
  let t := Sql.Dialect.postgres
  let mut r : Api.Router (AppFrame.State.WithCtx UserService.Permissions.Principal AppState) := Api.Router.empty
  r ← r.addRouteE (queryRoute Invoice "/api/invoices" (target := t))
  r ← r.addRouteE (queryRoute Customer "/api/customers" (target := t))
  r ← r.addRouteE (queryRoute InvoiceRow "/api/invoice-rows" (target := t))
  r ← r.addRouteE (queryRoute CustomerInvoiceSummary "/api/customer-invoice-summaries" (target := t))
  r ← r.addRouteE (queryRoute Translation "/api/translations" (target := t))
  r ← r.addRouteE (insertRoute Invoice "/api/invoices" (target := t))
  r ← r.addRouteE (insertRoute Customer "/api/customers" (target := t))
  r ← r.addRouteE (insertRoute InvoiceRow "/api/invoice-rows" (target := t))
  r ← r.addRouteE (insertRoute Translation "/api/translations" (target := t))
  r ← r.addRouteE (patchRoute Invoice "/api/invoices" (target := t))
  r ← r.addRouteE (patchRoute Customer "/api/customers" (target := t))
  r ← r.addRouteE (patchRoute InvoiceRow "/api/invoice-rows" (target := t))
  r ← r.addRouteE (patchRoute Translation "/api/translations" (target := t))
  r ← r.addRouteE (mergeRoute Invoice "/api/invoices" (target := t))
  r ← r.addRouteE (mergeRoute Customer "/api/customers" (target := t))
  r ← r.addRouteE (mergeRoute InvoiceRow "/api/invoice-rows" (target := t))
  r ← r.addRouteE (mergeRoute Translation "/api/translations" (target := t))
  r ← r.addRouteE (deleteRoute Invoice "/api/invoices" (target := t))
  r ← r.addRouteE (deleteRoute Customer "/api/customers" (target := t))
  r ← r.addRouteE (deleteRoute InvoiceRow "/api/invoice-rows" (target := t))
  r ← r.addRouteE (deleteRoute Translation "/api/translations" (target := t))
  r.addRoute sendInvoices.route
    |>.withMiddleware UserService.Permissions.authenticate
    |>.addRoute health.route
    |>.withBatching "/api/batch"

end ExampleBackend
