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

private def resolveQueryPermissions (entityName : String)
    (overrides : List String) : List AppFrame.UserService.Permission :=
  if overrides.isEmpty then
    [AppFrame.UserService.Permission.of entityName.toLower "query"]
  else
    overrides.map AppFrame.UserService.Permission.mk

/-- Default query permissions for a `Queryable` model `M`: the `@[db_query_permission ...]`
overrides when present, otherwise `[{entity}:query]` (e.g. `InvoiceRow` → `[invoicerow:query]`). -/
public def defaultQueryPermissions (M : Type) [Queryable M] : List AppFrame.UserService.Permission :=
  resolveQueryPermissions (Queryable.entityName M) (Queryable.queryPermissions M)

private def appendUniquePerm (acc : List AppFrame.UserService.Permission)
    (p : AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  if acc.contains p then acc else acc ++ [p]

private def appendUniquePerms (acc : List AppFrame.UserService.Permission)
    (ps : List AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  ps.foldl appendUniquePerm acc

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
        let dstPerms := resolveQueryPermissions dst.entityName dst.queryPermissions
        let perms1 := appendUniquePerms perms dstPerms
        match inc with
        | .ref _ nested => collectIncludePerms graph dst.source.name nested perms1
        | .many childQ => collectIncludePerms graph dst.source.name childQ.includes perms1

/-- Collect all query permissions required for `q`: the root model's effective query permissions
(`rootPerms?`, `@[db_query_permission]`, or `[{entity}:query]`) plus each included target model's
effective query permissions (`@[db_query_permission]` or `[{target}:query]`). -/
public def collectRequiredQueryPermissions (M : Type) [Queryable M] (graph : QueryGraph)
    (q : Query M) (rootPerms? : Option (List AppFrame.UserService.Permission) := none) :
    List AppFrame.UserService.Permission :=
  let rootPerms := rootPerms?.getD (defaultQueryPermissions M) |> appendUniquePerms []
  let rootTable := (Queryable.source M).name
  collectIncludePerms graph rootTable q.raw.includes rootPerms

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

private def addPermsMeta (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  perms.foldl (fun acc p => addPermMeta p acc) m

private def addTenantPermsMeta (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  perms.foldl (fun acc p => addTenantPermMeta p acc) m

/-- Attach post-validation global query authorization to a `Query M` route.
Requires the caller to hold the root model's effective query permissions (`permission?`,
`@[db_query_permission]`, or `[{entity}:query]`) and each included target model's effective
query permissions globally. -/
public def withGlobalQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let required := collectRequiredQueryPermissions M effectiveGraph w.ctx.val (some rootPerms)
      if principal.hasAllPermissions required then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermsMeta rootPerms)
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
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let q := w.ctx.val
      let required := collectRequiredQueryPermissions M effectiveGraph q (some rootPerms)
      let tenants := extractTopLevelTenantIds M q
      let allowed ← checkTenantPermissions w.inner principal tenants required
      if allowed then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addTenantPermsMeta rootPerms)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

meta section

private def queryRouteAuthHook : AppFrame.Repository.Queryable.HTTP.QueryRouteAuthHook := fun input => do
  let permOptTerm ← match input.permOverride? with
    | some p =>
      if !isValidPermissionLiteral p then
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
