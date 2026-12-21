module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import ExampleBackend.Database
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
  business : BusinessDb
  auth : UserService.Permissions.RequestAuthenticator
  deriving State.Stateful, DatabaseState

public instance : UserService.Permissions.ScopedPermissionChecker AppState :=
  .memberships AppState (b := .postgres)

@[http_route text get "/health", not_batchable]
public def health : String :=
  "ok"

public def buildRouter : IO (Api.Router AppState) := do
  let mut r : Api.Router (AppFrame.State.WithCtx UserService.Permissions.Principal AppState) := Api.Router.empty
  let invoices : RouteDatabase (State.WithCtx UserService.Permissions.Principal AppState) .postgres :=
    .service InvoicingService.schema
  r ← r.addRouteE (queryRoute Invoice "/api/invoices" (database := invoices))
  r ← r.addRouteE (queryRoute Customer "/api/customers" (database := invoices))
  r ← r.addRouteE (queryRoute InvoiceRow "/api/invoice-rows" (database := invoices))
  r ← r.addRouteE (queryRoute CustomerInvoiceSummary "/api/customer-invoice-summaries" (database := invoices))
  r ← r.addRouteE (queryRoute Translation "/api/translations" (database := invoices))
  r ← r.addRouteE (insertRoute Invoice "/api/invoices" (database := invoices))
  r ← r.addRouteE (insertRoute Customer "/api/customers" (database := invoices))
  r ← r.addRouteE (insertRoute InvoiceRow "/api/invoice-rows" (database := invoices))
  r ← r.addRouteE (insertRoute Translation "/api/translations" (database := invoices))
  r ← r.addRouteE (patchRoute Invoice "/api/invoices" (database := invoices))
  r ← r.addRouteE (patchRoute Customer "/api/customers" (database := invoices))
  r ← r.addRouteE (patchRoute InvoiceRow "/api/invoice-rows" (database := invoices))
  r ← r.addRouteE (patchRoute Translation "/api/translations" (database := invoices))
  r ← r.addRouteE (mergeRoute Invoice "/api/invoices" (database := invoices))
  r ← r.addRouteE (mergeRoute Customer "/api/customers" (database := invoices))
  r ← r.addRouteE (mergeRoute InvoiceRow "/api/invoice-rows" (database := invoices))
  r ← r.addRouteE (mergeRoute Translation "/api/translations" (database := invoices))
  r ← r.addRouteE (deleteRoute Invoice "/api/invoices" (database := invoices))
  r ← r.addRouteE (deleteRoute Customer "/api/customers" (database := invoices))
  r ← r.addRouteE (deleteRoute InvoiceRow "/api/invoice-rows" (database := invoices))
  r ← r.addRouteE (deleteRoute Translation "/api/translations" (database := invoices))
  r.addRoute sendInvoices.route
    |>.withMiddleware UserService.Permissions.authenticate
    |>.addRoute health.route
    |>.withBatching "/api/batch"

end ExampleBackend
