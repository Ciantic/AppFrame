module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.SQLx
public import AppFrame.Batching
public import AppFrame.UserService
public import AppFrame.UserService.Permissions
public import AppFrame.Repository.Queryable.Permissions
public import AppFrame.Repository.Insertable.Permissions
public import AppFrame.Repository.Patchable.Permissions
public import AppFrame.Repository.Mergeable.Permissions
public import AppFrame.Repository.Deleteable.Permissions
public import ExampleBackend.InvoicingService.Operations
public import ExampleBackend.InvoicingService

open AppFrame

namespace ExampleBackend

open InvoicingService
open InvoicingService.Operations
open AppFrame.Repository.Queryable.Permissions (queryRoute)
open AppFrame.Repository.Insertable.Permissions (insertRoute)
open AppFrame.Repository.Patchable.Permissions (patchRoute)
open AppFrame.Repository.Mergeable.Permissions (mergeRoute)
open AppFrame.Repository.Deleteable.Permissions (deleteRoute)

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
    |>.addRoute (queryRoute Invoice "/api/invoices")
    |>.addRoute (queryRoute Customer "/api/customers")
    |>.addRoute (queryRoute InvoiceRow "/api/invoice-rows")
    |>.addRoute (queryRoute CustomerInvoiceSummary "/api/customer-invoice-summaries")
    |>.addRoute (queryRoute Translation "/api/translations")
    |>.addRoute (insertRoute Invoice "/api/invoices")
    |>.addRoute (insertRoute Customer "/api/customers")
    |>.addRoute (insertRoute InvoiceRow "/api/invoice-rows")
    |>.addRoute (insertRoute Translation "/api/translations")
    |>.addRoute (patchRoute Invoice "/api/invoices")
    |>.addRoute (patchRoute Customer "/api/customers")
    |>.addRoute (patchRoute InvoiceRow "/api/invoice-rows")
    |>.addRoute (patchRoute Translation "/api/translations")
    |>.addRoute (mergeRoute Invoice "/api/invoices")
    |>.addRoute (mergeRoute Customer "/api/customers")
    |>.addRoute (mergeRoute InvoiceRow "/api/invoice-rows")
    |>.addRoute (mergeRoute Translation "/api/translations")
    |>.addRoute (deleteRoute Invoice "/api/invoices")
    |>.addRoute (deleteRoute Customer "/api/customers")
    |>.addRoute (deleteRoute InvoiceRow "/api/invoice-rows")
    |>.addRoute (deleteRoute Translation "/api/translations")
    |>.addRoute sendInvoices.route
    |>.withMiddleware UserService.Permissions.authenticate
    |>.addRoute health.route
    |>.withBatching "/api/batch"

end ExampleBackend
