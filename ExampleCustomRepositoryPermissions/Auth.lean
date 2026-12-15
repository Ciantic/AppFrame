module

public import Lean.Data.Json
public import AppFrame.State
public import AppFrame.HTTP
public import ExampleCustomRepositoryPermissions.Models

namespace ExampleCustomRepositoryPermissions

open AppFrame

/-- Authenticated caller session extracted from the `x-user-id` request header. -/
public structure UserSession where
  userId : UserId
  deriving BEq, Repr

/-- Typed HTTP error returned when a request lacks a valid `x-user-id` header (`401 Unauthorized`). -/
@[http_error unauthorized 401]
public inductive UnauthorizedError where
  | unauthorized (message : String)
  deriving Repr, BEq, HTTP.HttpError

/-- Middleware authenticating `x-user-id: <uuid>` into `State.WithCtx UserSession S`. -/
public def authenticateHeader {S : Type} :
    HTTP.Middleware S (State.WithCtx UserSession S) :=
  HTTP.Middleware.provideExcept (fun _ req => do
    match req.header "x-user-id" with
    | none =>
      return .error (HTTP.HttpError.toResponse (UnauthorizedError.unauthorized "Missing x-user-id header"))
    | some raw =>
      let trimmed := raw.trimAscii.toString
      match (Lean.fromJson? (Lean.Json.str trimmed) : Except String Primitives.UuidV7) with
      | .ok uuid => return .ok { userId := { value := uuid } }
      | .error _ =>
        return .error (HTTP.HttpError.toResponse (UnauthorizedError.unauthorized "Invalid x-user-id header")))
    |>.withMeta (fun m => { m with requireAuth := true })
    |>.withErrors UnauthorizedError

end ExampleCustomRepositoryPermissions