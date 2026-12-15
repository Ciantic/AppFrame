module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.SQLx
public import AppFrame.Repository.Api
public import ExampleCustomRepositoryPermissions.Models
public import ExampleCustomRepositoryPermissions.Auth
public import ExampleCustomRepositoryPermissions.Permissions

namespace ExampleCustomRepositoryPermissions

open AppFrame
open AppFrame.Repository.Api (queryRoute publicInsertRoute insertRoute patchRoute deleteRoute)

public structure AppState where
  db : SQLx.Db
  deriving State.Stateful

@[http_route text get "/health", not_batchable]
public def health : String :=
  "ok"

public def buildRouter : Api.Router AppState :=
  (Api.Router.empty : Api.Router (State.WithCtx UserSession AppState))
    |>.addRoute (queryRoute Estate "/api/estates")
    |>.addRoute (publicInsertRoute Estate "/api/estates")
    |>.addRoute (patchRoute Estate "/api/estates")
    |>.addRoute (deleteRoute Estate "/api/estates")
    |>.addRoute (queryRoute Building "/api/buildings")
    |>.addRoute (insertRoute Building "/api/buildings")
    |>.addRoute (patchRoute Building "/api/buildings")
    |>.addRoute (deleteRoute Building "/api/buildings")
    |>.withMiddleware authenticateHeader
    |>.addRoute health.route

end ExampleCustomRepositoryPermissions