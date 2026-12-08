module

public meta import Lean
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Queryable.HTTP
public meta import AppFrame.Repository.Queryable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Queryable.Permissions

open AppFrame.Repository.Queryable
open AppFrame.UserService.Permissions

/-- Default query permission for a `Queryable` model `M` (e.g. `InvoiceRow` → `invoicerow:query`). -/
public def defaultQueryPermission (M : Type) [Queryable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Queryable.entityName M).toLower "query"

private def appendUniquePerm (acc : List AppFrame.UserService.Permission)
    (p : AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  if acc.contains p then acc else acc ++ [p]

private partial def collectIncludePerms (graph : QueryGraph) (tableName : String)
    (includes : List (String × RawInclude))
    (acc : List AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  includes.foldl (init := acc) fun perms (relName, inc) =>
    match graph.findRelation? tableName relName with
    | none => perms
    | some rel =>
      match graph.findTable? rel.dstTable with
      | none => perms
      | some dst =>
        let dstPerm := AppFrame.UserService.Permission.of dst.entityName.toLower "query"
        let perms1 := appendUniquePerm perms dstPerm
        match inc with
        | .ref _ nested => collectIncludePerms graph dst.source.name nested perms1
        | .many childQ => collectIncludePerms graph dst.source.name childQ.includes perms1

/-- Collect all query permissions required for `q`: the root model's query permission
(default `{entity}:query`) plus `{target}:query` for every active `include` branch. -/
public def collectRequiredQueryPermissions (M : Type) [Queryable M] (graph : QueryGraph)
    (q : Query M) (rootPerm? : Option AppFrame.UserService.Permission := none) :
    List AppFrame.UserService.Permission :=
  let rootPerm := rootPerm?.getD (defaultQueryPermission M)
  let rootTable := (Queryable.source M).name
  collectIncludePerms graph rootTable q.raw.includes [rootPerm]

private partial def collectTopLevelTenantIdsFromFilter (tenantColName : String)
    (f : RawFilter) (acc : OwnerTenantSet) : OwnerTenantSet :=
  match f with
  | .and children =>
    children.foldl (fun s child => collectTopLevelTenantIdsFromFilter tenantColName child s) acc
  | .or _ =>
    acc
  | .leaf field op val =>
    if field != tenantColName then
      acc
    else
      match op, val with
      | .eq, .scalar j _ =>
        match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
        | .ok tid => acc ++ OwnerTenantSet.singleton tid
        | .error _ => acc
      | .any, .list js _ _ =>
        js.foldl (init := acc) fun s item =>
          match (Lean.fromJson? item : Except String AppFrame.UserService.TenantId) with
          | .ok tid => s ++ OwnerTenantSet.singleton tid
          | .error _ => s
      | _, _ => acc

/-- Extract owner `TenantId`s constrained at the top level (`AND`-level) of `q.raw.filters`.
Never descends into `or` branches; returns `OwnerTenantSet.empty` if the model has no
owner-tenant column or if the query does not constrain it at the top level. -/
public def extractTopLevelTenantIds (M : Type) [Queryable M] (q : Query M) : OwnerTenantSet :=
  match (Queryable.columns M).find? (·.isOwnerTenant) with
  | none => OwnerTenantSet.empty
  | some ownerCol =>
    q.raw.filters.foldl
      (fun acc f => collectTopLevelTenantIdsFromFilter ownerCol.name f acc)
      OwnerTenantSet.empty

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

/-- Attach post-validation global query authorization to a `Query M` route.
Requires the caller to hold the root `{entity}:query` permission and `{target}:query`
for every active `include` branch globally. -/
public def withGlobalQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerm := permission?.getD (defaultQueryPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let required := collectRequiredQueryPermissions M effectiveGraph w.ctx.val (some rootPerm)
      if principal.hasAllPermissions required then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermMeta rootPerm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Attach post-validation tenant-scoped query authorization to a `Query M` route.
If the caller holds all required permissions (root + active `include`s) globally, cross-tenant
queries are allowed. Otherwise, top-level (`AND`-level) `filters` must constrain the model's
owner-tenant column (`eq` or `any`), and every missing permission is checked against every
referenced tenant via `TenantPermissionChecker`. -/
public def withTenantQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerm := permission?.getD (defaultQueryPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let q := w.ctx.val
      let required := collectRequiredQueryPermissions M effectiveGraph q (some rootPerm)
      let tenants := extractTopLevelTenantIds M q
      let allowed ← checkTenantPermissions w.inner principal tenants required
      if allowed then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addTenantPermMeta rootPerm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

meta section

private def isValidQueryPermLiteral (s : String) : Bool :=
  !s.any Char.isWhitespace &&
  s == s.toLower &&
  match s.splitOn ":" with
  | [scope, action] => !scope.isEmpty && !action.isEmpty
  | _ => false

private def queryRouteAuthHook : AppFrame.Repository.Queryable.HTTP.QueryRouteAuthHook := fun input => do
  let permOptTerm ← match input.permOverride? with
    | some p =>
      if !isValidQueryPermLiteral p then
        throwError "query_route: invalid `permission` `{p}`; expected lowercase `scope:action` with no whitespace"
      `(some (AppFrame.UserService.Permission.mk $(Lean.Syntax.mkStrLit p)))
    | none => `(none)
  let graphOptTerm ← match input.graphTerm? with
    | some g => `(some $g)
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
      AppFrame.Repository.Queryable.Permissions.withTenantQueryAuth $modelId $baseRoute
        (graph? := $graphOptTerm) (permission? := $permOptTerm)
    )
    return { extraBinders := #[bPrincipal, bChecker], wrappedRoute := wrapped }
  else
    let bPrincipal ← `(Lean.Parser.Term.instBinder|
      [AppFrame.State.FromState S AppFrame.UserService.Permissions.Principal])
    let wrapped ← `(
      AppFrame.Repository.Queryable.Permissions.withGlobalQueryAuth $modelId $baseRoute
        (graph? := $graphOptTerm) (permission? := $permOptTerm)
    )
    return { extraBinders := #[bPrincipal], wrappedRoute := wrapped }

meta initialize
  AppFrame.Repository.Queryable.HTTP.registerQueryRouteAuthHook queryRouteAuthHook

end

end AppFrame.Repository.Queryable.Permissions
