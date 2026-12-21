module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.State.Core
public import AppFrame.Api.Core
public import AppFrame.Api.Route
public import AppFrame.Api.Helpers
public import AppFrame.Api.Error
public import AppFrame.Api.ErrorDeriving
public import AppFrame.Api.Json
public import AppFrame.UserService.Permissions.Core

namespace AppFrame.UserService.Permissions

/-- Concrete request authenticator value for application state `S`. -/
public structure RequestAuthenticator where
  authenticate : AppFrame.Api.Request → IO (Option Principal)

/-- Typeclass for authenticating an incoming API request from application state `S`. -/
public class Authenticator (S : Type) where
  authenticate : S → AppFrame.Api.Request → IO (Option Principal)

public instance (priority := low) {S : Type} [AppFrame.State.FromState S RequestAuthenticator] :
    Authenticator S where
  authenticate s req :=
    (AppFrame.State.FromState.fromState s : RequestAuthenticator).authenticate req

public instance (priority := 5) {E S : Type} [Authenticator S] :
    Authenticator (AppFrame.State.WithCtx E S) where
  authenticate w req := Authenticator.authenticate w.inner req

/-- Development/testing authenticator that resolves a metadata header (default `x-user`) via `lookup`. -/
public def devHeaderAuthenticator (lookup : String → IO (Option Principal))
    (headerName : String := "x-user") : RequestAuthenticator :=
  { authenticate := fun req =>
      match req.meta headerName with
      | some raw =>
        let trimmed := raw.trimAscii.toString
        if trimmed.isEmpty then pure none else lookup trimmed
      | none => pure none }

/-- Typed API error returned when a request is unauthenticated (`401 Unauthorized`). -/
@[api_error unauthorized 401]
public inductive UnauthorizedError where
  | unauthorized (message : String)
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Typed API error returned when a caller lacks required permissions (`403 Forbidden`). -/
@[api_error forbidden 403]
public inductive ForbiddenError where
  | forbidden (message : String)
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Construct a `401 Unauthorized` JSON error response. -/
public def unauthorizedResponse (message : String := "Authentication required") : AppFrame.Api.Response :=
  UnauthorizedError.unauthorized message |> AppFrame.Api.ApiError.toResponse

/-- Construct a `403 Forbidden` JSON error response. -/
public def forbiddenResponse (message : String := "Insufficient permissions") : AppFrame.Api.Response :=
  ForbiddenError.forbidden message |> AppFrame.Api.ApiError.toResponse

/-- Wrapper for optionally authenticated callers, attached to state via `authenticateOptional`. -/
public structure OptionalPrincipal where
  principal? : Option Principal
  deriving Repr, BEq, Inhabited

private def appendUniquePerms (existing : List String)
    (perms : List AppFrame.UserService.Permission) : List String :=
  perms.foldl (fun acc perm =>
    if acc.contains perm.value then acc else acc ++ [perm.value]) existing

private def addPermissions (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.Api.RouteMeta) : AppFrame.Api.RouteMeta :=
  { m with permissions := appendUniquePerms m.permissions perms }

private def addTenantPermissions (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.Api.RouteMeta) : AppFrame.Api.RouteMeta :=
  { m with scopedPermissions := appendUniquePerms m.scopedPermissions perms }

/-- State-enriching `Middleware` that authenticates the caller (`401` if unauthenticated)
and attaches `Principal` to state as `WithCtx Principal S`. -/
public def authenticate {S : Type} [Authenticator S] :
    AppFrame.Api.Middleware S (AppFrame.State.WithCtx Principal S) :=
  AppFrame.Api.Middleware.ofFn (fun next state req => do
    match ← Authenticator.authenticate state req with
    | some principal => next { ctx := principal, inner := state } req
    | none => return unauthorizedResponse)
    |>.withMeta (fun m => { m with requireAuth := true })
    |>.withErrors UnauthorizedError

/-- State-enriching `Middleware` for optionally authenticated routes; never short-circuits with `401`.
Attaches `OptionalPrincipal` to state as `WithCtx OptionalPrincipal S`. -/
public def authenticateOptional {S : Type} [Authenticator S] :
    AppFrame.Api.Middleware S (AppFrame.State.WithCtx OptionalPrincipal S) :=
  AppFrame.Api.Middleware.ofFn fun next state req => do
    let principal? ← Authenticator.authenticate state req
    next { ctx := { principal? }, inner := state } req

/-- `Middleware` requiring global permission `perm` (`403` if absent).
Requires `Principal` in state `S` (provided by `authenticate` or injected on connect). -/
public def requirePerm {S : Type} [AppFrame.State.FromState S Principal]
    (perm : AppFrame.UserService.Permission) : AppFrame.Api.Middleware S S :=
  AppFrame.Api.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasPermission (.global perm) then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (addPermissions [perm])
    |>.withErrors ForbiddenError

/-- `Middleware` requiring all global permissions in `perms` (`403` if any are absent).
Requires `Principal` in state `S` (provided by `authenticate` or injected on connect). -/
public def requirePerms {S : Type} [AppFrame.State.FromState S Principal]
    (perms : List AppFrame.UserService.Permission) : AppFrame.Api.Middleware S S :=
  AppFrame.Api.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasAllPermissions (perms.map ScopedPermission.global) then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (addPermissions perms)
    |>.withErrors ForbiddenError

/-- Post-validation `Middleware` checking `perm` globally or in every owner tenant extracted by `extractTenants`.
Reads `Principal` and `Api.Validated I` from state `S` without re-authenticating. -/
public def afterTenantPermWith {S I : Type}
    [AppFrame.State.FromState S Principal]
    [AppFrame.State.FromState S (AppFrame.Api.Validated I)]
    [ScopedPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractTenants : I → OwnerTenantSet) :
    AppFrame.Api.Middleware S S :=
  AppFrame.Api.Middleware.ofFn (fun next state req => do
    let principal : Principal := AppFrame.State.FromState.fromState state
    let validated : AppFrame.Api.Validated I := AppFrame.State.FromState.fromState state
    let allowed ← checkTenantPermissions state principal (extractTenants validated.val) [perm]
    if allowed then
      next state req
    else
      return forbiddenResponse)
    |>.withMeta (fun m => addTenantPermissions [perm]
      { m with databaseKeys := ScopedPermissionChecker.databaseKeys (S := S) ++ m.databaseKeys })
    |>.withErrors ForbiddenError

/-- Post-validation `Middleware` checking `perm` globally or in every owner tenant of `I`.
Reads `Principal` and `Api.Validated I` from state `S` without re-authenticating. -/
public def afterTenantPerm {S I : Type}
    [AppFrame.State.FromState S Principal]
    [AppFrame.State.FromState S (AppFrame.Api.Validated I)]
    [ScopedPermissionChecker S]
    [OwnerTenantIds I]
    (perm : AppFrame.UserService.Permission) : AppFrame.Api.Middleware S S :=
  afterTenantPermWith (I := I) perm OwnerTenantIds.ownerTenantIds

/-- Extractor requiring global permission `perm` on the `Principal` in state `S`. -/
public structure Require (perm : AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perm : AppFrame.UserService.Permission} [AppFrame.State.FromState S Principal] :
    AppFrame.Api.FromRequest S (Require perm) where
  withExtracted state _ k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasPermission (.global perm) then
      k { principal }
    else
      pure forbiddenResponse
  errors := AppFrame.Api.ApiError.errorSpecs ForbiddenError

/-- Extractor requiring all global permissions in `perms` on the `Principal` in state `S`. -/
public structure RequireAll (perms : List AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perms : List AppFrame.UserService.Permission} [AppFrame.State.FromState S Principal] :
    AppFrame.Api.FromRequest S (RequireAll perms) where
  withExtracted state _ k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    if principal.hasAllPermissions (perms.map ScopedPermission.global) then
      k { principal }
    else
      pure forbiddenResponse
  errors := AppFrame.Api.ApiError.errorSpecs ForbiddenError

/-- Extractor for a JSON request body `I` authorized against `perm` globally or in every owner tenant of `I`.
Reads `Principal` from state `S` (provided by `authenticate` or injected on connect). -/
public structure TenantAuthorized (perm : AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perm : AppFrame.UserService.Permission}
    [AppFrame.State.FromState S Principal] [OwnerTenantIds I] [ScopedPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] [AppFrame.Schema.OptSchema I] :
    AppFrame.Api.FromRequestBody S (TenantAuthorized perm I) where
  withExtracted state req k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    AppFrame.Api.withValidatedJsonBody req fun (val : I) => do
      let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) [perm]
      if allowed then
        k { principal, value := val }
      else
        pure forbiddenResponse
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  bodySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := AppFrame.Api.appendUniqueErrors
    (AppFrame.Api.appendUniqueErrors
      (AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError)
      (AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError))
    (AppFrame.Api.ApiError.errorSpecs ForbiddenError)

/-- Extractor for a JSON request body `I` authorized against all `perms` globally or in every owner tenant of `I`.
Reads `Principal` from state `S` (provided by `authenticate` or injected on connect). -/
public structure TenantAuthorizedAll (perms : List AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perms : List AppFrame.UserService.Permission}
    [AppFrame.State.FromState S Principal] [OwnerTenantIds I] [ScopedPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] [AppFrame.Schema.OptSchema I] :
    AppFrame.Api.FromRequestBody S (TenantAuthorizedAll perms I) where
  withExtracted state req k := do
    let principal : Principal := AppFrame.State.FromState.fromState state
    AppFrame.Api.withValidatedJsonBody req fun (val : I) => do
      let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) perms
      if allowed then
        k { principal, value := val }
      else
        pure forbiddenResponse
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  bodySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := AppFrame.Api.appendUniqueErrors
    (AppFrame.Api.appendUniqueErrors
      (AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError)
      (AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError))
    (AppFrame.Api.ApiError.errorSpecs ForbiddenError)

end AppFrame.UserService.Permissions
