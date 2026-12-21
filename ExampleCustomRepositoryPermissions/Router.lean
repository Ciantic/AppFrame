module

public import AppFrame
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.Db
import AppFrame.Postgres
public import AppFrame.Repository.Api
public import ExampleCustomRepositoryPermissions.Models
public import ExampleCustomRepositoryPermissions.Auth
public import ExampleCustomRepositoryPermissions.Permissions

namespace ExampleCustomRepositoryPermissions

open AppFrame
open AppFrame.Repository.Api (queryRoute publicInsertRoute insertRoute patchRoute deleteRoute)

public structure AppState where
  db : AppFrame.Db .postgres
  deriving State.Stateful

@[http_route text get "/health", not_batchable]
public def health : String :=
  "ok"

public def buildRouter : Except Sql.PlanError (Api.Router AppState) := do
  let mut r : Api.Router (State.WithCtx UserSession AppState) := Api.Router.empty
  r := r |>.addRoute (← queryRoute Estate "/api/estates" (database := .single .postgres))
  r := r |>.addRoute (← publicInsertRoute Estate "/api/estates" (database := .single .postgres))
  r := r |>.addRoute (← patchRoute Estate "/api/estates" (database := .single .postgres))
  r := r |>.addRoute (← deleteRoute Estate "/api/estates" (database := .single .postgres))
  r := r |>.addRoute (← queryRoute Building "/api/buildings" (database := .single .postgres))
  r := r |>.addRoute (← insertRoute Building "/api/buildings" (database := .single .postgres))
  r := r |>.addRoute (← patchRoute Building "/api/buildings" (database := .single .postgres))
  r := r |>.addRoute (← deleteRoute Building "/api/buildings" (database := .single .postgres))
  pure <| r
    |>.withMiddleware authenticateHeader
    |>.addRoute health.route

end ExampleCustomRepositoryPermissions