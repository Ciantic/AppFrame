module

public meta import Lean
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Insertable.HTTP
public meta import AppFrame.Repository.Insertable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Insertable.Permissions

open AppFrame.Repository.Insertable
open AppFrame.UserService.Permissions

/-- Default insert permission for an `Insertable` model `M` (e.g. `Invoice` → `invoice:insert`). -/
public def defaultInsertPermission (M : Type) [Insertable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Insertable.entityName M).toLower "insert"

/-- Extract all owner `TenantId`s referenced across a batch of `Insertable.Insert M` records. -/
public def extractBatchTenantIds (M : Type) [Insertable M]
    (inserts : Array (Insertable.Insert M)) : OwnerTenantSet :=
  inserts.foldl (init := OwnerTenantSet.empty) fun acc item =>
    match Insertable.extractOwnerTenantJson? (M := M) item with
    | none => acc
    | some j =>
      match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
      | .ok tid => acc ++ OwnerTenantSet.singleton tid
      | .error _ => acc

private def addPermMeta (perm : AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  let perms := if m.permissions.contains perm.value then m.permissions else m.permissions ++ [perm.value]
  { m with permissions := perms }

private def addTenantPermMeta (perm : AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  let perms :=
    if m.tenantPermissions.contains perm.value then m.tenantPermissions
    else m.tenantPermissions ++ [perm.value]
  { m with tenantPermissions := perms }

/-- Attach post-validation global insert authorization to an `Insertable` route.
Requires the caller to hold `{entity}:insert` (or `permission?`) globally. -/
public def withGlobalInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      if principal.hasPermission perm then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Attach post-validation tenant-scoped insert authorization to an `Insertable` route.
If the caller holds `{entity}:insert` globally, cross-tenant batches are allowed. Otherwise,
every tenant referenced in the batch is checked via `TenantPermissionChecker`. -/
public def withTenantInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let tenants := extractBatchTenantIds M w.ctx.val
      let allowed ← checkTenantPermissions w.inner principal tenants [perm]
      if allowed then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addTenantPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

meta section

private def isValidInsertPermLiteral (s : String) : Bool :=
  !s.any Char.isWhitespace &&
  s == s.toLower &&
  match s.splitOn ":" with
  | [scope, action] => !scope.isEmpty && !action.isEmpty
  | _ => false

private def insertRouteAuthHook : AppFrame.Repository.Insertable.HTTP.InsertRouteAuthHook := fun input => do
  let permOptTerm ← match input.permOverride? with
    | some p =>
      if !isValidInsertPermLiteral p then
        throwError "insert_route: invalid `permission` `{p}`; expected lowercase `scope:action` with no whitespace"
      `(some (AppFrame.UserService.Permission.mk $(Lean.Syntax.mkStrLit p)))
    | none => `(none)
  let useTenant :=
    input.authMode == .tenant || (input.authMode == .auto && input.hasOwnerTenant)
  let modelId := input.modelId
  let baseRoute := input.baseRouteTerm
  if useTenant then
    let bPrincipal ← `(Lean.Parser.Term.instBinder|
      [AppFrame.State.FromState S AppFrame.UserService.Permissions.Principal])
    let bChecker ← `(Lean.Parser.Term.instBinder|
      [AppFrame.UserService.Permissions.TenantPermissionChecker S])
    let wrapped ← `(
      AppFrame.Repository.Insertable.Permissions.withTenantInsertAuth $modelId $baseRoute
        (permission? := $permOptTerm)
    )
    return { extraBinders := #[bPrincipal, bChecker], wrappedRoute := wrapped }
  else
    let bPrincipal ← `(Lean.Parser.Term.instBinder|
      [AppFrame.State.FromState S AppFrame.UserService.Permissions.Principal])
    let wrapped ← `(
      AppFrame.Repository.Insertable.Permissions.withGlobalInsertAuth $modelId $baseRoute
        (permission? := $permOptTerm)
    )
    return { extraBinders := #[bPrincipal], wrappedRoute := wrapped }

meta initialize
  AppFrame.Repository.Insertable.HTTP.registerInsertRouteAuthHook insertRouteAuthHook

end

end AppFrame.Repository.Insertable.Permissions
