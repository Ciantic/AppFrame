module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.SQLx
public import AppFrame.Batching
public import AppFrame.UserService
public import AppFrame.UserService.Permissions
public import ExampleBackend.InvoicingService

open AppFrame

namespace ExampleBackend

public structure AppState where
  tx : SQLx.TxNestable
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.TenantChecker
  deriving State.FromState, State.WithTxState

@[http_route text get "/health", http_not_batchable]
public def health : String :=
  "ok"

public def buildRouter : IO (HTTP.Router AppState) :=
  HTTP.Router.empty
    |>.addRoute health.route
    |>.scope UserService.Permissions.authenticate InvoicingService.router
    |>.withBatching "/api/batch"

end ExampleBackend
