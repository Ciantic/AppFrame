module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.State.Core
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Helpers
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

/-- Development/testing authenticator that resolves a header (default `x-user`) via `lookup`. -/
public def devHeaderAuthenticator (lookup : String → IO (Option Principal))
    (headerName : String := "x-user") : RequestAuthenticator :=
  { authenticate := fun req =>
      match req.header headerName with
      | some raw =>
        let trimmed := raw.trimAscii.toString
        if trimmed.isEmpty then pure none else lookup trimmed
      | none => pure none }

/-- Construct a `401 Unauthorized` JSON error response. -/
public def unauthorizedResponse (message : String := "Authentication required") : AppFrame.HTTP.Response :=
  AppFrame.HTTP.JsonErrorResponse.mk "unauthorized" message
    |> AppFrame.HTTP.Response.json (status := 401)

/-- Construct a `403 Forbidden` JSON error response. -/
public def forbiddenResponse (message : String := "Insufficient permissions") : AppFrame.HTTP.Response :=
  AppFrame.HTTP.JsonErrorResponse.mk "forbidden" message
    |> AppFrame.HTTP.Response.json (status := 403)

/-- `RouteExt.beforeValidation` guard requiring an authenticated caller (`401` if unauthenticated). -/
public def beforeAuth {S : Type} [Authenticator S] :
    S → AppFrame.HTTP.Request → IO (Option AppFrame.HTTP.Response) :=
  fun state req => do
    match ← Authenticator.authenticate state req with
    | some _ => return none
    | none => return some unauthorizedResponse

/-- `RouteExt.beforeValidation` guard requiring global permission `perm` (`401` or `403`). -/
public def beforeGlobalPerm {S : Type} [Authenticator S] (perm : AppFrame.UserService.Permission) :
    S → AppFrame.HTTP.Request → IO (Option AppFrame.HTTP.Response) :=
  fun state req => do
    match ← Authenticator.authenticate state req with
    | none => return some unauthorizedResponse
    | some principal =>
      if principal.hasPermission perm then
        return none
      else
        return some forbiddenResponse

/-- `RouteExt.beforeValidation` guard over application state `S` (providing `Authenticator S`
and `TenantPermissionChecker S`, typically via `FromState`) that authenticates the caller
(`401`) and, when the `X-Tenant-Id` header is present and non-empty, checks `perm` against
that tenant (`400` if invalid UUID, `403` if denied) before request parsing/validation.
When the header is absent or empty, returns `none` so `afterValidation` performs the
tenant check. -/
public def beforeHeaderTenantPerm {S : Type} [Authenticator S] [TenantPermissionChecker S]
    (perm : AppFrame.UserService.Permission)
    (headerName : String := "x-tenant-id") :
    S → AppFrame.HTTP.Request → IO (Option AppFrame.HTTP.Response) :=
  fun state req => do
    match ← Authenticator.authenticate state req with
    | none => return some unauthorizedResponse
    | some principal =>
      match req.header headerName with
      | none => return none
      | some raw =>
        let trimmed := raw.trimAscii.toString
        if trimmed.isEmpty then
          return none
        match AppFrame.Primitives.Uuid.parse trimmed with
        | .errors _ =>
          return some (AppFrame.HTTP.JsonErrorResponse.mk "invalid_header"
            s!"Invalid '{headerName}' header: expected UUID"
            |> AppFrame.HTTP.Response.json (status := 400))
        | .ok uuid =>
          let tenantId : AppFrame.UserService.TenantId := { value := uuid }
          let allowed ← checkTenantPermission state principal tenantId perm
          if allowed then
            return none
          else
            return some forbiddenResponse

/-- `RouteExt.afterValidation` guard checking `perm` globally or in every owner tenant extracted by `extractTenants`. -/
public def afterTenantPermWith {S I : Type} [Authenticator S] [TenantPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractTenants : I → OwnerTenantSet) :
    S → AppFrame.HTTP.Request → I → IO (Option AppFrame.HTTP.Response) :=
  fun state req input => do
    match ← Authenticator.authenticate state req with
    | none => return some unauthorizedResponse
    | some principal =>
      let allowed ← checkTenantPermissions state principal (extractTenants input) [perm]
      if allowed then
        return none
      else
        return some forbiddenResponse

/-- `RouteExt.afterValidation` guard checking `perm` globally or in every owner tenant of `I`. -/
public def afterTenantPerm {S I : Type} [Authenticator S] [TenantPermissionChecker S] [OwnerTenantIds I]
    (perm : AppFrame.UserService.Permission) : S → AppFrame.HTTP.Request → I → IO (Option AppFrame.HTTP.Response) :=
  afterTenantPermWith perm OwnerTenantIds.ownerTenantIds

/-- Require an authenticated `Principal`, short-circuiting with `401` if unauthenticated. -/
public instance {S : Type} [Authenticator S] : AppFrame.HTTP.FromRequest S Principal where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | some principal => k principal
    | none => pure unauthorizedResponse

/-- Extractor for optionally authenticated endpoints; never short-circuits with `401`. -/
public structure OptionalPrincipal where
  principal? : Option Principal
  deriving Repr, BEq, Inhabited

public instance {S : Type} [Authenticator S] : AppFrame.HTTP.FromRequest S OptionalPrincipal where
  withExtracted state req k := do
    let principal? ← Authenticator.authenticate state req
    k { principal? }

/-- Extractor requiring global permission `perm` on the authenticated `Principal`. -/
public structure Require (perm : AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perm : AppFrame.UserService.Permission} [Authenticator S] :
    AppFrame.HTTP.FromRequest S (Require perm) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      if principal.hasPermission perm then
        k { principal }
      else
        pure forbiddenResponse

/-- Extractor requiring all global permissions in `perms` on the authenticated `Principal`. -/
public structure RequireAll (perms : List AppFrame.UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perms : List AppFrame.UserService.Permission} [Authenticator S] :
    AppFrame.HTTP.FromRequest S (RequireAll perms) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      if principal.hasAllPermissions perms then
        k { principal }
      else
        pure forbiddenResponse

/-- Extractor for a JSON request body `I` authorized against `perm` globally or in every owner tenant of `I`. -/
public structure TenantAuthorized (perm : AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perm : AppFrame.UserService.Permission}
    [Authenticator S] [OwnerTenantIds I] [TenantPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] :
    AppFrame.HTTP.FromRequestBody S (TenantAuthorized perm I) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      AppFrame.HTTP.withValidatedJsonBody req fun (val : I) => do
        let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) [perm]
        if allowed then
          k { principal, value := val }
        else
          pure forbiddenResponse

/-- Extractor for a JSON request body `I` authorized against all `perms` globally or in every owner tenant of `I`. -/
public structure TenantAuthorizedAll (perms : List AppFrame.UserService.Permission) (I : Type) where
  principal : Principal
  value : I
  deriving Repr, BEq

public instance {S I : Type} {perms : List AppFrame.UserService.Permission}
    [Authenticator S] [OwnerTenantIds I] [TenantPermissionChecker S]
    [Lean.FromJson I] [AppFrame.Validation.Validatable I] :
    AppFrame.HTTP.FromRequestBody S (TenantAuthorizedAll perms I) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      AppFrame.HTTP.withValidatedJsonBody req fun (val : I) => do
        let allowed ← checkTenantPermissions state principal (OwnerTenantIds.ownerTenantIds val) perms
        if allowed then
          k { principal, value := val }
        else
          pure forbiddenResponse

/-- Wrap a `Route S` to require an authenticated caller (`401` if unauthenticated). -/
public def requireAuthRoute {S : Type} [Authenticator S] (route : AppFrame.HTTP.Route S) : AppFrame.HTTP.Route S :=
  { route with
    handler := fun state req => do
      match ← Authenticator.authenticate state req with
      | some _ => route.handler state req
      | none => pure unauthorizedResponse }

/-- Wrap a `Route S` to require global permission `perm` (`401` or `403`). -/
public def requirePermRoute {S : Type} [Authenticator S] (perm : AppFrame.UserService.Permission) (route : AppFrame.HTTP.Route S) :
    AppFrame.HTTP.Route S :=
  { route with
    handler := fun state req => do
      match ← Authenticator.authenticate state req with
      | none => pure unauthorizedResponse
      | some principal =>
        if principal.hasPermission perm then
          route.handler state req
        else
          pure forbiddenResponse }

/-- Wrap a `Route S` to require all global permissions in `perms` (`401` or `403`). -/
public def requirePermsRoute {S : Type} [Authenticator S] (perms : List AppFrame.UserService.Permission) (route : AppFrame.HTTP.Route S) :
    AppFrame.HTTP.Route S :=
  { route with
    handler := fun state req => do
      match ← Authenticator.authenticate state req with
      | none => pure unauthorizedResponse
      | some principal =>
        if principal.hasAllPermissions perms then
          route.handler state req
        else
          pure forbiddenResponse }

end AppFrame.UserService.Permissions
