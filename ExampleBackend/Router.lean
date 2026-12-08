module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.SQLx
public import AppFrame.Batching
public import AppFrame.UserService
public import AppFrame.UserService.Permissions
public import ExampleBackend.InvoicingService.Operations
public import ExampleBackend.InvoicingService

open AppFrame

namespace ExampleBackend

open InvoicingService
open InvoicingService.Operations

public structure AppState where
  db : SQLx.Db
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.TenantChecker
  deriving State.Stateful

@[http_route text get "/health", http_not_batchable]
public def health : String :=
  "ok"

public def buildRouter : IO (HTTP.Router AppState) :=
  (HTTP.Router.empty : HTTP.Router (AppFrame.State.WithCtx UserService.Permissions.Principal AppState))
    |>.addRoute Invoice.queryRoute
    |>.addRoute Customer.queryRoute
    |>.addRoute InvoiceRow.queryRoute
    |>.addRoute CustomerInvoiceSummary.queryRoute
    |>.addRoute Translation.queryRoute
    |>.addRoute Invoice.insertRoute
    |>.addRoute Customer.insertRoute
    |>.addRoute InvoiceRow.insertRoute
    |>.addRoute Translation.insertRoute
    |>.addRoute sendInvoices.route
    |>.withMiddleware UserService.Permissions.authenticate
    |>.addRoute health.route
    |>.withBatching "/api/batch"

end ExampleBackend
