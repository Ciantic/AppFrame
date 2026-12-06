module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.State.Core
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Route
public import AppFrame.HTTP.Helpers
public import AppFrame.HTTP.Error
public import AppFrame.HTTP.ErrorDeriving
public import AppFrame.HTTP.Json
public import AppFrame.UserService.Permissions.Core

namespace AppFrame.UserService.Permissions

/-- Concrete request authenticator value for application state `S`. -/
public structure RequestAuthenticator where
  authenticate : AppFrame.HTTP.Request → IO (Option Principal)

/-- Typeclass for authenticating an incoming HTTP request from application state `S`. -/
public class Authenticator (S : Type) where
  authenticate : S → AppFrame.HTTP.Request → IO (Option Principal)

public instance (priority := low) {S : Type} [AppFrame.State.FromState S RequestAuthenticator] :
    Authenticator S where
  authenticate s req :=
    (AppFrame.State.FromState.fromState s : RequestAuthenticator).authenticate req

public instance (priority := 5) {E S : Type} [Authenticator S] :
    Authenticator (AppFrame.State.WithCtx E S) where
  authenticate w req := Authenticator.authenticate w.inner req

/-- Development/testing authenticator that resolves a header (default `x-user`) via `lookup`. -/
public def devHeaderAuthenticator (lookup : String → IO (Option Principal))
    (headerName : String := "x-user") : RequestAuthenticator :=
  { authenticate := fun req =>
      match req.header headerName with
      | some raw =>
        let trimmed := raw.trimAscii.toString
        if trimmed.isEmpty then pure none else lookup trimmed
      | none => pure none }

/-- Typed HTTP error returned when a request is unauthenticated (`401 Unauthorized`). -/
@[http_error unauthorized 401]
public inductive UnauthorizedError where
  | unauthorized (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Typed HTTP error returned when a caller lacks required permissions (`403 Forbidden`). -/
@[http_error forbidden 403]
public inductive ForbiddenError where
  | forbidden (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Construct a `401 Unauthorized` JSON error response. -/
public def unauthorizedResponse (message : String := "Authentication required") : AppFrame.HTTP.Response :=
  UnauthorizedError.unauthorized message |> AppFrame.HTTP.HttpError.toResponse

/-- Construct a `403 Forbidden` JSON error response. -/
public def forbiddenResponse (message : String := "Insufficient permissions") : AppFrame.HTTP.Response :=
  ForbiddenError.forbidden message |> AppFrame.HTTP.HttpError.toResponse

/-- Wrapper for optionally authenticated callers, attached to state via `authenticateOptional`. -/
public structure OptionalPrincipal where
  principal? : Option Principal
  deriving Repr, BEq, Inhabited

private def appendUniquePerms (existing : List String)
    (perms : List AppFrame.UserService.Permission) : List String :=
  perms.foldl (fun acc perm =>
    if acc.contains perm.value then acc else acc ++ [perm.value]) existing

private def addPermissions (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  { m with permissions := appendUniquePerms m.permissions perms }

private def addTenantPermissions (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  { m with tenantPermissions := appendUniquePerms m.tenantPermissions perms }

/-- State-enriching `Middleware` that authenticates the caller (`401` if unauthenticated)
and attaches `Principal` to state as `WithCtx Principal S`. -/
public def authenticate {S : Type} [Authenticator S] :
    AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx Principal S) :=
  AppFrame.HTTP.Middleware.ofFn (fun next state req => do
    match ← Authenticator.authenticate state req with
    | some principal => next { ctx := principal, inner := state } req
    | none => return unauthorizedResponse)
    |>.withMeta (fun m => { m with requireAuth := true })
    |>.withErrors UnauthorizedError

/-- State-enriching `Middleware` for optionally authenticated routes; never short-circuits with `401`.
Attaches `OptionalPrincipal` to state as `WithCtx OptionalPrincipal S`. -/
public def authenticateOptional {S : Type} [Authenticator S] :
    AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx OptionalPrincipal S) :=
  AppFrame.HTTP.Middleware.ofFn fun next state req => do
    let principal? ← Authenticator.authenticate state req
    next { ctx := { principal? }, inner := state } req

/-- `Middleware` requiring global permission `perm` (`403` if absent).
Requires `Principal` in state `S` (provided by `authenticate`). -/
public def requirePerm {S : Type} [AppFrame.State.FromState S Principal]
    (perm : AppFrame.UserService.Permission) : AppFrame.HTTP.Middleware S S :=
  AppFrame.HTTP.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasPermission perm then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (addPermissions [perm])
    |>.withErrors ForbiddenError

/-- `Middleware` requiring all global permissions in `perms` (`403` if any are absent).
Requires `Principal` in state `S` (provided by `authenticate`). -/
public def requirePerms {S : Type} [AppFrame.State.FromState S Principal]
    (perms : List AppFrame.UserService.Permission) : AppFrame.HTTP.Middleware S S :=
  AppFrame.HTTP.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasAllPermissions perms then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (addPermissions perms)
    |>.withErrors ForbiddenError

/-- Post-validation `Middleware` checking `perm` globally or in every owner tenant extracted by `extractTenants`.
Reads `Principal` and `HTTP.Validated I` from state `S` without re-authenticating. -/
public def afterTenantPermWith {S I : Type}
    [AppFrame.State.FromState S Principal]
    [AppFrame.State.FromState S (AppFrame.HTTP.Validated I)]
    [TenantPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractTenants : I → OwnerTenantSet) :
    AppFrame.HTTP.Middleware S S :=
  AppFrame.HTTP.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    let validated : AppFrame.HTTP.Validated I := AppFrame.State.FromState.fromState state
    let allowed ← checkTenantPermissions state principal (extractTenants validated.val) [perm]
    if allowed then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (addTenantPermissions [perm])
    |>.withErrors ForbiddenError

/-- Post-validation `Middleware` checking `perm` globally or in every owner tenant of `I`.
Reads `Principal` and `HTTP.Validated I` from state `S` without re-authenticating. -/
public def afterTenantPerm {S I : Type}
    [AppFrame.State.FromState S Principal]
    [AppFrame.State.FromState S (AppFrame.HTTP.Validated I)]
    [TenantPermissionChecker S]
    [OwnerTenantIds I]
    (perm : AppFrame.UserService.Permission) : AppFrame.HTTP.Middleware S S :=
  afterTenantPermWith (I := I) perm OwnerTenantIds.ownerTenantIds

/-- Extractor requiring global permission `perm` on the `Principal` in state `S`. -/
public structure Require (perm : AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perm : AppFrame.UserService.Permission} [AppFrame.State.FromState S Principal] :
    AppFrame.HTTP.FromRequest S (Require perm) where
  withExtracted state _ k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasPermission perm then
      k { principal }
    else
      pure forbiddenResponse
  errors := AppFrame.HTTP.HttpError.errorSpecs ForbiddenError

/-- Extractor requiring all global permissions in `perms` on the `Principal` in state `S`. -/
public structure RequireAll (perms : List AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perms : List AppFrame.UserService.Permission} [AppFrame.State.FromState S Principal] :
    AppFrame.HTTP.FromRequest S (RequireAll perms) where
  withExtracted state _ k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasAllPermissions perms then
      k { principal }
    else
      pure forbiddenResponse
  errors := AppFrame.HTTP.HttpError.errorSpecs ForbiddenError

/-- Extractor for a JSON request body `I` authorized against `perm` globally or in every owner tenant of `I`.
Reads `Principal` from state `S` (provided by `authenticate`). -/
public structure TenantAuthorized (perm : AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perm : AppFrame.UserService.Permission}
    [AppFrame.State.FromState S Principal] [OwnerTenantIds I] [TenantPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] [AppFrame.Schema.OptSchema I] :
    AppFrame.HTTP.FromRequestBody S (TenantAuthorized perm I) where
  withExtracted state req k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    AppFrame.HTTP.withValidatedJsonBody req fun (val : I) => do
      let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) [perm]
      if allowed then
        k { principal, value := val }
      else
        pure forbiddenResponse
  bodySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := AppFrame.HTTP.appendUniqueErrors
    (AppFrame.HTTP.appendUniqueErrors
      (AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError)
      (AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError))
    (AppFrame.HTTP.HttpError.errorSpecs ForbiddenError)

/-- Extractor for a JSON request body `I` authorized against all `perms` globally or in every owner tenant of `I`.
Reads `Principal` from state `S` (provided by `authenticate`). -/
public structure TenantAuthorizedAll (perms : List AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perms : List AppFrame.UserService.Permission}
    [AppFrame.State.FromState S Principal] [OwnerTenantIds I] [TenantPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] [AppFrame.Schema.OptSchema I] :
    AppFrame.HTTP.FromRequestBody S (TenantAuthorizedAll perms I) where
  withExtracted state req k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    AppFrame.HTTP.withValidatedJsonBody req fun (val : I) => do
      let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) perms
      if allowed then
        k { principal, value := val }
      else
        pure forbiddenResponse
  bodySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := AppFrame.HTTP.appendUniqueErrors
    (AppFrame.HTTP.appendUniqueErrors
      (AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError)
      (AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError))
    (AppFrame.HTTP.HttpError.errorSpecs ForbiddenError)

end AppFrame.UserService.Permissions
