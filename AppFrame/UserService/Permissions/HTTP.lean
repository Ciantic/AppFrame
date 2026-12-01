module

public import Lean.Data.Json
public import AppFrame.Common.Validation.Core
public import AppFrame.Runner.State.Core
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers
public import AppFrame.Runner.HTTPServer.Json
public import AppFrame.UserService.Permissions.Core

namespace UserService.Permissions

/-- Concrete request authenticator value for application state `S`. -/
public structure RequestAuthenticator where
  authenticate : HTTPServer.Request → IO (Option Principal)

/-- Typeclass for authenticating an incoming HTTP request from application state `S`. -/
public class Authenticator (S : Type) where
  authenticate : S → HTTPServer.Request → IO (Option Principal)

public instance (priority := low) {S : Type} [State.FromState S RequestAuthenticator] :
    Authenticator S where
  authenticate s req :=
    (State.FromState.fromState s : RequestAuthenticator).authenticate req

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
public def unauthorizedResponse (message : String := "Authentication required") : HTTPServer.Response :=
  HTTPServer.Response.json (HTTPServer.JsonErrorResponse.mk "unauthorized" message) (status := 401)

/-- Construct a `403 Forbidden` JSON error response. -/
public def forbiddenResponse (message : String := "Insufficient permissions") : HTTPServer.Response :=
  HTTPServer.Response.json (HTTPServer.JsonErrorResponse.mk "forbidden" message) (status := 403)

/-- `RouteExt.beforeValidation` guard requiring an authenticated caller (`401` if unauthenticated). -/
public def beforeAuth {S : Type} [Authenticator S] :
    S → HTTPServer.Request → IO (Option HTTPServer.Response) :=
  fun state req => do
    match ← Authenticator.authenticate state req with
    | some _ => return none
    | none => return some unauthorizedResponse

/-- `RouteExt.beforeValidation` guard requiring global permission `perm` (`401` or `403`). -/
public def beforeGlobalPerm {S : Type} [Authenticator S] (perm : UserService.Permission) :
    S → HTTPServer.Request → IO (Option HTTPServer.Response) :=
  fun state req => do
    match ← Authenticator.authenticate state req with
    | none => return some unauthorizedResponse
    | some principal =>
      if principal.hasPermission perm then
        return none
      else
        return some forbiddenResponse

/-- `RouteExt.afterValidation` guard checking `perm` globally or in every tenant extracted by `extractTenants`. -/
public def afterTenantPermList {S α : Type} [Authenticator S] [TenantPermissionChecker S]
    (perm : UserService.Permission) (extractTenants : α → List UserService.TenantId) :
    S → HTTPServer.Request → α → IO (Option HTTPServer.Response) :=
  fun state req input => do
    match ← Authenticator.authenticate state req with
    | none => return some unauthorizedResponse
    | some principal =>
      let allowed ← checkTenantPermissions state principal (extractTenants input) [perm]
      if allowed then
        return none
      else
        return some forbiddenResponse

/-- `RouteExt.afterValidation` guard checking `perm` globally or in every tenant of `α`. -/
public def afterTenantPerm {S α : Type} [Authenticator S] [TenantPermissionChecker S] [HasTenants α]
    (perm : UserService.Permission) : S → HTTPServer.Request → α → IO (Option HTTPServer.Response) :=
  afterTenantPermList perm HasTenants.tenantIds

/-- Typeclass for extracting `UserService.TenantId`s from a validated route input `I`
(with access to application state `S` and the incoming `HTTPServer.Request` in `IO`).
Applications can implement `ExtractTenants S MyInput` directly (for example to look up
tenants from a database or header), or derive/implement `HasTenants MyInput` for pure extraction. -/
public class ExtractTenants (S : Type) (I : Type) where
  extractTenants : S → HTTPServer.Request → I → IO (List UserService.TenantId)

/-- Helper typeclass for optional tenant extraction on a tuple component (defaults to `[]`). -/
public class MaybeExtractTenants (S : Type) (α : Type) where
  extractTenants : S → HTTPServer.Request → α → IO (List UserService.TenantId)

public instance {S α : Type} [ExtractTenants S α] : MaybeExtractTenants S α where
  extractTenants := ExtractTenants.extractTenants

public instance (priority := low) {S α : Type} : MaybeExtractTenants S α where
  extractTenants _ _ _ := pure []

public instance (priority := high) {S α β : Type}
    [ExtractTenants S α] [MaybeExtractTenants S β] : ExtractTenants S (α × β) where
  extractTenants state req := fun (a, b) => do
    let tsA ← ExtractTenants.extractTenants state req a
    let tsB ← MaybeExtractTenants.extractTenants state req b
    pure (tsA ++ tsB)

public instance {S α β : Type}
    [MaybeExtractTenants S α] [ExtractTenants S β] : ExtractTenants S (α × β) where
  extractTenants state req := fun (a, b) => do
    let tsA ← MaybeExtractTenants.extractTenants state req a
    let tsB ← ExtractTenants.extractTenants state req b
    pure (tsA ++ tsB)

public instance (priority := low) {S α : Type} [HasTenants α] : ExtractTenants S α where
  extractTenants _ _ x := pure (HasTenants.tenantIds x)

/-- Attach a `beforeValidation` global permission check (`401` or `403`) to a `RouteExt`. -/
public def withGlobalPermission {S I : Type} [Authenticator S]
    (perm : UserService.Permission) (route : HTTPServer.RouteExt S I) : HTTPServer.RouteExt S I :=
  route.withBeforeValidation (beforeGlobalPerm perm)

/-- Attach `beforeValidation` authentication (`401`) and `afterValidation` tenant permission (`403`)
guards to a `RouteExt` using an explicit `extractTenants` function. -/
public def withTenantPermissionBy {S I : Type}
    [Authenticator S] [TenantPermissionChecker S]
    (perm : UserService.Permission) (extractTenants : I → List UserService.TenantId)
    (route : HTTPServer.RouteExt S I) : HTTPServer.RouteExt S I :=
  route
    |>.withBeforeValidation beforeAuth
    |>.withAfterValidation (afterTenantPermList perm extractTenants)

/-- Attach `beforeValidation` authentication (`401`) and `afterValidation` tenant permission (`403`)
guards to a `RouteExt` whose validated input `I` implements `ExtractTenants S I`
(including any `HasTenants` type or tuple containing at least one `ExtractTenants` parameter). -/
public def withTenantPermission {S I : Type}
    [Authenticator S] [TenantPermissionChecker S] [ExtractTenants S I]
    (perm : UserService.Permission) (route : HTTPServer.RouteExt S I) : HTTPServer.RouteExt S I :=
  route
    |>.withBeforeValidation beforeAuth
    |>.withAfterValidation fun state req input => do
      match ← Authenticator.authenticate state req with
      | none => return some unauthorizedResponse
      | some principal =>
        let tenants ← ExtractTenants.extractTenants state req input
        let allowed ← checkTenantPermissions state principal tenants [perm]
        if allowed then
          return none
        else
          return some forbiddenResponse

/-- Require an authenticated `Principal`, short-circuiting with `401` if unauthenticated. -/
public instance {S : Type} [Authenticator S] : HTTPServer.FromRequest S Principal where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | some principal => k principal
    | none => pure unauthorizedResponse

/-- Extractor for optionally authenticated endpoints; never short-circuits with `401`. -/
public structure OptionalPrincipal where
  principal? : Option Principal
  deriving Repr, BEq, Inhabited

public instance {S : Type} [Authenticator S] : HTTPServer.FromRequest S OptionalPrincipal where
  withExtracted state req k := do
    let principal? ← Authenticator.authenticate state req
    k { principal? }

/-- Extractor requiring global permission `perm` on the authenticated `Principal`. -/
public structure Require (perm : UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perm : UserService.Permission} [Authenticator S] :
    HTTPServer.FromRequest S (Require perm) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      if principal.hasPermission perm then
        k { principal }
      else
        pure forbiddenResponse

/-- Extractor requiring all global permissions in `perms` on the authenticated `Principal`. -/
public structure RequireAll (perms : List UserService.Permission) where
  principal : Principal
  deriving Repr, BEq

public instance {S : Type} {perms : List UserService.Permission} [Authenticator S] :
    HTTPServer.FromRequest S (RequireAll perms) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      if principal.hasAllPermissions perms then
        k { principal }
      else
        pure forbiddenResponse

/-- Extractor for a JSON request body `α` authorized against `perm` globally or in every tenant of `α`. -/
public structure TenantAuthorized (perm : UserService.Permission) (α : Type) where
  principal : Principal
  value : α
  deriving Repr, BEq

public instance {S α : Type} {perm : UserService.Permission}
    [Authenticator S] [HasTenants α] [TenantPermissionChecker S]
    [Lean.FromJson α] [Common.Validation.Validatable α] :
    HTTPServer.FromRequestBody S (TenantAuthorized perm α) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      HTTPServer.withValidatedJsonBody req fun (val : α) => do
        let allowed ← checkTenantPermissions state principal (HasTenants.tenantIds val) [perm]
        if allowed then
          k { principal, value := val }
        else
          pure forbiddenResponse

/-- Extractor for a JSON request body `α` authorized against all `perms` globally or in every tenant of `α`. -/
public structure TenantAuthorizedAll (perms : List UserService.Permission) (α : Type) where
  principal : Principal
  value : α
  deriving Repr, BEq

public instance {S α : Type} {perms : List UserService.Permission}
    [Authenticator S] [HasTenants α] [TenantPermissionChecker S]
    [Lean.FromJson α] [Common.Validation.Validatable α] :
    HTTPServer.FromRequestBody S (TenantAuthorizedAll perms α) where
  withExtracted state req k := do
    match ← Authenticator.authenticate state req with
    | none => pure unauthorizedResponse
    | some principal =>
      HTTPServer.withValidatedJsonBody req fun (val : α) => do
        let allowed ← checkTenantPermissions state principal (HasTenants.tenantIds val) perms
        if allowed then
          k { principal, value := val }
        else
          pure forbiddenResponse

/-- Wrap a `Route S` to require an authenticated caller (`401` if unauthenticated). -/
public def requireAuthRoute {S : Type} [Authenticator S] (route : HTTPServer.Route S) : HTTPServer.Route S :=
  { route with
    handler := fun state req => do
      match ← Authenticator.authenticate state req with
      | some _ => route.handler state req
      | none => pure unauthorizedResponse }

/-- Wrap a `Route S` to require global permission `perm` (`401` or `403`). -/
public def requirePermRoute {S : Type} [Authenticator S] (perm : UserService.Permission) (route : HTTPServer.Route S) :
    HTTPServer.Route S :=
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
public def requirePermsRoute {S : Type} [Authenticator S] (perms : List UserService.Permission) (route : HTTPServer.Route S) :
    HTTPServer.Route S :=
  { route with
    handler := fun state req => do
      match ← Authenticator.authenticate state req with
      | none => pure unauthorizedResponse
      | some principal =>
        if principal.hasAllPermissions perms then
          route.handler state req
        else
          pure forbiddenResponse }

end UserService.Permissions
