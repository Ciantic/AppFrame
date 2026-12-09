module

public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Queryable.HTTP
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

/-- Typeclass dispatching automatic query route authorization based on `QueryOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires
`[TenantPermissionChecker S]` and `[TenantFilterable M]`. -/
public class AutoQueryAuth (M : Type) (S : Type) (scope : QueryOwnershipScope) where
  wrap :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) →
    Option QueryGraph →
    Option AppFrame.UserService.Permission →
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)

public instance {M S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.State.FromState S Principal] :
    AutoQueryAuth M S .global where
  wrap route graph? permission? :=
    withGlobalQueryAuth M route (graph? := graph?) (permission? := permission?)

public instance {M S : Type} [Queryable M] [OptQueryGraph M] [TenantFilterable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoQueryAuth M S .tenant where
  wrap route graph? permission? :=
    withTenantQueryAuth M route (graph? := graph?) (permission? := permission?)

/-- Build an authenticated composable `GET` `HTTP.Route` for a `Queryable` model `M`,
automatically choosing tenant-scoped or global authorization from `QueryOwnership M scope`.
For explicit auth mode selection, see `globalQueryRoute`, `tenantQueryRoute`, or
`AppFrame.Repository.Queryable.HTTP.publicQueryRoute`. -/
public def queryRoute (M : Type) (path : String)
    {S : Type} {scope : QueryOwnershipScope}
    [Queryable M] [OptQueryGraph M] [QueryOwnership M scope]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AutoQueryAuth M S scope]
    (operationId : Option String := none)
    (defaultLimit : Nat := 50)
    (maxLimit : Nat := 200)
    (maxFilterDepth : Nat := 16)
    (maxFilterNodes : Nat := 128)
    (maxIncludeDepth : Nat := 3)
    (graph : Option QueryGraph := none)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hLimits : 1 ≤ defaultLimit ∧ defaultLimit ≤ maxLimit := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let base := AppFrame.Repository.Queryable.HTTP.publicQueryRoute M path
    (operationId := operationId)
    (defaultLimit := defaultLimit)
    (maxLimit := maxLimit)
    (maxFilterDepth := maxFilterDepth)
    (maxFilterNodes := maxFilterNodes)
    (maxIncludeDepth := maxIncludeDepth)
    (graph := graph)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hLimits := hLimits)
  AutoQueryAuth.wrap (M := M) (S := S) (scope := scope) base graph permission

/-- Build a globally-authenticated composable `GET` `HTTP.Route` for a `Queryable` model `M`
(requires `[FromState S Principal]` and global `{entity}:query`, even on tenant-scoped models). -/
public def globalQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    (operationId : Option String := none)
    (defaultLimit : Nat := 50)
    (maxLimit : Nat := 200)
    (maxFilterDepth : Nat := 16)
    (maxFilterNodes : Nat := 128)
    (maxIncludeDepth : Nat := 3)
    (graph : Option QueryGraph := none)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hLimits : 1 ≤ defaultLimit ∧ defaultLimit ≤ maxLimit := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let base := AppFrame.Repository.Queryable.HTTP.publicQueryRoute M path
    (operationId := operationId)
    (defaultLimit := defaultLimit)
    (maxLimit := maxLimit)
    (maxFilterDepth := maxFilterDepth)
    (maxFilterNodes := maxFilterNodes)
    (maxIncludeDepth := maxIncludeDepth)
    (graph := graph)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hLimits := hLimits)
  withGlobalQueryAuth M base (graph? := graph) (permission? := permission)

/-- Build a tenant-scoped composable `GET` `HTTP.Route` for a tenant-owned `Queryable` model `M`.
Requires `QueryOwnership M .tenant`, `TenantFilterable M` (owner-tenant column allows `eq` or `any`),
`[FromState S Principal]`, and `[TenantPermissionChecker S]`. -/
public def tenantQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [QueryOwnership M .tenant] [TenantFilterable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [TenantPermissionChecker S]
    (operationId : Option String := none)
    (defaultLimit : Nat := 50)
    (maxLimit : Nat := 200)
    (maxFilterDepth : Nat := 16)
    (maxFilterNodes : Nat := 128)
    (maxIncludeDepth : Nat := 3)
    (graph : Option QueryGraph := none)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hLimits : 1 ≤ defaultLimit ∧ defaultLimit ≤ maxLimit := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let base := AppFrame.Repository.Queryable.HTTP.publicQueryRoute M path
    (operationId := operationId)
    (defaultLimit := defaultLimit)
    (maxLimit := maxLimit)
    (maxFilterDepth := maxFilterDepth)
    (maxFilterNodes := maxFilterNodes)
    (maxIncludeDepth := maxIncludeDepth)
    (graph := graph)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hLimits := hLimits)
  withTenantQueryAuth M base (graph? := graph) (permission? := permission)

end AppFrame.Repository.Queryable.Permissions
