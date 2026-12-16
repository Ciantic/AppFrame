module

public import AppFrame.Repository.Api
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.Api

namespace AppFrame.UserService.Permissions

open AppFrame.Postgres (WriteGuards)
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Queryable.Api
open AppFrame.Repository.Insertable
open AppFrame.Repository.Insertable.Api
open AppFrame.Repository.Patchable
open AppFrame.Repository.Patchable.Api
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Mergeable.Api
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Deleteable.Api

private def appendUniquePerm (acc : List AppFrame.UserService.Permission)
    (p : AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  if acc.contains p then acc else acc ++ [p]

private def appendUniquePerms (acc : List AppFrame.UserService.Permission)
    (ps : List AppFrame.UserService.Permission) : List AppFrame.UserService.Permission :=
  ps.foldl appendUniquePerm acc

private def addPermValue (perm : AppFrame.UserService.Permission)
    (existing : List String) : List String :=
  if existing.contains perm.value then existing else existing ++ [perm.value]

public def withGlobalMeta (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.Api.RouteMeta) : AppFrame.Api.RouteMeta :=
  let next := perms.foldl (fun acc p => { acc with permissions := addPermValue p acc.permissions }) m
  next.addErrors (AppFrame.Api.ApiError.errorSpecs ForbiddenError)

public def withScopedMeta (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.Api.RouteMeta) : AppFrame.Api.RouteMeta :=
  let next := perms.foldl (fun acc p => { acc with scopedPermissions := addPermValue p acc.scopedPermissions }) m
  next.addErrors (AppFrame.Api.ApiError.errorSpecs ForbiddenError)

public def checkGlobalRowAuth {S R : Type} [AppFrame.State.FromState S Principal]
    (perm : AppFrame.UserService.Permission) (state : S) (_items : Array R) :
    IO (Except AppFrame.Api.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  if principal.hasPermission (.global perm) then
    return .ok ()
  else
    return .error forbiddenResponse

public def checkTenantRowAuth {S R : Type}
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractGuard : R → String → Option Lean.Json)
    (state : S) (items : Array R) : IO (Except AppFrame.Api.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  for item in items do
    let allowed ← match extractGuard item "tenantId" with
      | none => checkScopedPermission state principal (.global perm)
      | some j =>
        match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
        | .ok tid => checkScopedPermission state principal (.tenant tid perm)
        | .error _ => pure false
    if !allowed then
      return .error forbiddenResponse
  return .ok ()

public def checkUserRowAuth {S R : Type}
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractGuard : R → String → Option Lean.Json)
    (state : S) (items : Array R) : IO (Except AppFrame.Api.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  for item in items do
    let allowed ← match extractGuard item "userId" with
      | none => checkScopedPermission state principal (.global perm)
      | some j =>
        match (Lean.fromJson? j : Except String AppFrame.UserService.UserId) with
        | .ok uid => checkScopedPermission state principal (.user uid perm)
        | .error _ => pure false
    if !allowed then
      return .error forbiddenResponse
  return .ok ()

public def checkTenantUserRowAuth {S R : Type}
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractGuard : R → String → Option Lean.Json)
    (state : S) (items : Array R) : IO (Except AppFrame.Api.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  for item in items do
    let tidOpt : Except Unit (Option AppFrame.UserService.TenantId) :=
      match extractGuard item "tenantId" with
      | none => .ok none
      | some j =>
        match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
        | .ok tid => .ok (some tid)
        | .error _ => .error ()
    let uidOpt : Except Unit (Option AppFrame.UserService.UserId) :=
      match extractGuard item "userId" with
      | none => .ok none
      | some j =>
        match (Lean.fromJson? j : Except String AppFrame.UserService.UserId) with
        | .ok uid => .ok (some uid)
        | .error _ => .error ()
    let allowed ← match tidOpt, uidOpt with
      | .ok (some tid), .ok (some uid) =>
        checkScopedPermission state principal (.tenantUser tid uid perm)
      | .ok (some tid), .ok none =>
        checkScopedPermission state principal (.tenant tid perm)
      | .ok none, .ok (some uid) =>
        checkScopedPermission state principal (.user uid perm)
      | .ok none, .ok none =>
        checkScopedPermission state principal (.global perm)
      | _, _ => pure false
    if !allowed then
      return .error forbiddenResponse
  return .ok ()

/-! ### Queryable Permissions -/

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

private partial def collectTopLevelFilterValues {α : Type} [Lean.FromJson α] [BEq α]
    (colName : String) (f : RawFilter) (acc : Array α) : Array α :=
  match f with
  | .and children =>
    children.foldl (fun s child => collectTopLevelFilterValues colName child s) acc
  | .or _ =>
    acc
  | .leaf field op val =>
    if field != colName then
      acc
    else
      match op, val with
      | .eq, .scalar j _ =>
        match (Lean.fromJson? j : Except String α) with
        | .ok v => if acc.contains v then acc else acc.push v
        | .error _ => acc
      | .any, .list js _ _ =>
        js.foldl (init := acc) fun s item =>
          match (Lean.fromJson? item : Except String α) with
          | .ok v => if s.contains v then s else s.push v
          | .error _ => s
      | _, _ => acc

/-- Extract values of `colName` constrained at the top level (`AND`-level) of `q.raw.filters`
via `eq` or `any`. Never descends into `or` branches. -/
public def extractTopLevelFilterValues {M : Type} [Queryable M]
    (α : Type) [Lean.FromJson α] [BEq α] (colName : String) (q : Query M) : Array α :=
  q.raw.filters.foldl
    (fun acc f => collectTopLevelFilterValues colName f acc)
    #[]

/-- Extract owner `TenantId`s constrained at the top level (`AND`-level) of `q.raw.filters`. -/
public def extractTopLevelTenantIds (M : Type) [Queryable M] (q : Query M) : OwnerTenantSet :=
  let tids := extractTopLevelFilterValues AppFrame.UserService.TenantId "tenantId" q
  OwnerTenantSet.ofList tids.toList

/-- Extract `UserId`s constrained at the top level (`AND`-level) of `q.raw.filters`. -/
public def extractTopLevelUserIds (M : Type) [Queryable M] (q : Query M) :
    Array AppFrame.UserService.UserId :=
  extractTopLevelFilterValues AppFrame.UserService.UserId "userId" q

public def authorizeGlobalQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  if principal.hasAllPermissions (required.map ScopedPermission.global) then
    return .ok q
  else
    return .error forbiddenResponse

public def authorizeTenantQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  let tenants := extractTopLevelTenantIds M q
  let allowed ←
    if tenants.isEmpty then
      checkScopedPermissions state principal (required.map ScopedPermission.global)
    else
      let checks := tenants.toList.flatMap fun tid => required.map (ScopedPermission.tenant tid)
      checkScopedPermissions state principal checks
  if allowed then
    return .ok q
  else
    return .error forbiddenResponse

public def authorizeUserQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  let users := extractTopLevelUserIds M q
  let allowed ← checkUserPermissions state principal users required
  if allowed then
    return .ok q
  else
    return .error forbiddenResponse

public def authorizeTenantUserQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  let tenants := extractTopLevelTenantIds M q
  let users := extractTopLevelUserIds M q
  let allowed ←
    match !tenants.isEmpty, !users.isEmpty with
    | true, true => checkTenantUserPermissions state principal tenants users required
    | true, false =>
      let checks := tenants.toList.flatMap fun tid => required.map (ScopedPermission.tenant tid)
      checkScopedPermissions state principal checks
    | false, true =>
      let checks := users.toList.flatMap fun uid => required.map (ScopedPermission.user uid)
      checkScopedPermissions state principal checks
    | false, false =>
      checkScopedPermissions state principal (required.map ScopedPermission.global)
  if allowed then
    return .ok q
  else
    return .error forbiddenResponse

/-- Attach post-validation global query authorization to a `Query M` route. -/
public def withGlobalQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  authorizeQuery route
    (fun state q => authorizeGlobalQuery M effectiveGraph rootPerms state q)
    (updateMeta := withGlobalMeta rootPerms)

/-- Attach post-validation tenant-scoped query authorization to a `Query M` route. -/
public def withTenantQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  authorizeQuery route
    (fun state q => authorizeTenantQuery M effectiveGraph rootPerms state q)
    (updateMeta := withScopedMeta rootPerms)

/-- Attach post-validation user-scoped query authorization to a `Query M` route. -/
public def withUserQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  authorizeQuery route
    (fun state q => authorizeUserQuery M effectiveGraph rootPerms state q)
    (updateMeta := withScopedMeta rootPerms)

/-- Attach post-validation composite tenant+user query authorization to a `Query M` route. -/
public def withTenantUserQueryAuth (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let rootPerms := match permission? with
    | some p => [p]
    | none => defaultQueryPermissions M
  authorizeQuery route
    (fun state q => authorizeTenantUserQuery M effectiveGraph rootPerms state q)
    (updateMeta := withScopedMeta rootPerms)

/-- Typeclass dispatching `UserService` query route authorization based on `GuardScope`. -/
public class AutoQueryAuth (M : Type) [Queryable M] (S : Type) (scope : GuardScope) where
  authorize : S → QueryAuthContext M → IO (Except AppFrame.Api.Response (Query M))
  updateMeta : QueryGraph → AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta

public instance {M S : Type} [Queryable M]
    [AppFrame.State.FromState S Principal] :
    AutoQueryAuth M S .global where
  authorize state ctx :=
    authorizeGlobalQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withGlobalMeta (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoQueryAuth M S .tenant where
  authorize state ctx :=
    authorizeTenantQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoQueryAuth M S .user where
  authorize state ctx :=
    authorizeUserQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoQueryAuth M S .tenantUser where
  authorize state ctx :=
    authorizeTenantUserQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (defaultQueryPermissions M)

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Queryable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoQueryAuth M S scope] :
    QueryAuthorizer S M where
  authorize := AutoQueryAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoQueryAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `GET` `HTTP.Route` for a `Queryable` model `M`. -/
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
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let base := publicQueryRoute M path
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

/-- Build a tenant-scoped composable `GET` `HTTP.Route` for a tenant-guarded `Queryable` model `M`. -/
public def tenantQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [WriteGuards M ["tenantId"]] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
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
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let base := publicQueryRoute M path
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

/-! ### Insertable Permissions -/

/-- Default insert permission for an `Insertable` model `M` (e.g. `Invoice` → `invoice:insert`). -/
public def defaultInsertPermission (M : Type) [Insertable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Insertable.entityName M).toLower "insert"

/-- Attach post-validation global insert authorization to an `Insertable` route. -/
public def withGlobalInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped insert authorization to an `Insertable` route. -/
public def withTenantInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Insertable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation user-scoped insert authorization to an `Insertable` route. -/
public def withUserInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route
    (checkUserRowAuth perm (Insertable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation composite tenant+user insert authorization to an `Insertable` route. -/
public def withTenantUserInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route
    (checkTenantUserRowAuth perm (Insertable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Typeclass dispatching `UserService` insert authorization based on `GuardScope`. -/
public class AutoInsertAuth (M : Type) [Insertable M] (S : Type) (scope : GuardScope) where
  authorize : S → Array (Insertable.Insert M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] :
    AutoInsertAuth M S .global where
  authorize := checkGlobalRowAuth (defaultInsertPermission M)
  updateMeta := withGlobalMeta [defaultInsertPermission M]

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoInsertAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultInsertPermission M) (Insertable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultInsertPermission M]

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoInsertAuth M S .user where
  authorize := checkUserRowAuth (defaultInsertPermission M) (Insertable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultInsertPermission M]

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoInsertAuth M S .tenantUser where
  authorize := checkTenantUserRowAuth (defaultInsertPermission M) (Insertable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultInsertPermission M]

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Insertable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoInsertAuth M S scope] :
    InsertAuthorizer S M where
  authorize := AutoInsertAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoInsertAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `POST` `HTTP.Route` for an `Insertable` model `M`. -/
public def globalInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let base := publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalInsertAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `POST` `HTTP.Route` for a tenant-guarded `Insertable` model `M`. -/
public def tenantInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let base := publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantInsertAuth M base (permission? := permission)

/-! ### Patchable Permissions -/

/-- Default patch permission for a `Patchable` model `M` (e.g. `Invoice` → `invoice:patch`). -/
public def defaultPatchPermission (M : Type) [Patchable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Patchable.entityName M).toLower "patch"

/-- Attach post-validation global patch authorization to a `Patchable` route. -/
public def withGlobalPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped patch authorization to a `Patchable` route. -/
public def withTenantPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Patchable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation user-scoped patch authorization to a `Patchable` route. -/
public def withUserPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route
    (checkUserRowAuth perm (Patchable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation composite tenant+user patch authorization to a `Patchable` route. -/
public def withTenantUserPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route
    (checkTenantUserRowAuth perm (Patchable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Typeclass dispatching `UserService` patch authorization based on `GuardScope`. -/
public class AutoPatchAuth (M : Type) [Patchable M] (S : Type) (scope : GuardScope) where
  authorize : S → Array (Patchable.Patch M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] :
    AutoPatchAuth M S .global where
  authorize := checkGlobalRowAuth (defaultPatchPermission M)
  updateMeta := withGlobalMeta [defaultPatchPermission M]

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoPatchAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultPatchPermission M) (Patchable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultPatchPermission M]

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoPatchAuth M S .user where
  authorize := checkUserRowAuth (defaultPatchPermission M) (Patchable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultPatchPermission M]

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoPatchAuth M S .tenantUser where
  authorize := checkTenantUserRowAuth (defaultPatchPermission M) (Patchable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultPatchPermission M]

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Patchable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoPatchAuth M S scope] :
    PatchAuthorizer S M where
  authorize := AutoPatchAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoPatchAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `PATCH` `HTTP.Route` for a `Patchable` model `M`. -/
public def globalPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let base := publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalPatchAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PATCH` `HTTP.Route` for a tenant-guarded `Patchable` model `M`. -/
public def tenantPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
  let base := publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantPatchAuth M base (permission? := permission)

/-! ### Mergeable Permissions -/

/-- Default merge permission for a `Mergeable` model `M` (e.g. `Invoice` → `invoice:merge`). -/
public def defaultMergePermission (M : Type) [Mergeable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Mergeable.entityName M).toLower "merge"

/-- Attach post-validation global merge authorization to a `Mergeable` route. -/
public def withGlobalMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped merge authorization to a `Mergeable` route. -/
public def withTenantMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Mergeable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation user-scoped merge authorization to a `Mergeable` route. -/
public def withUserMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route
    (checkUserRowAuth perm (Mergeable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation composite tenant+user merge authorization to a `Mergeable` route. -/
public def withTenantUserMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route
    (checkTenantUserRowAuth perm (Mergeable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Typeclass dispatching `UserService` merge authorization based on `GuardScope`. -/
public class AutoMergeAuth (M : Type) [Mergeable M] (S : Type) (scope : GuardScope) where
  authorize : S → Array (Mergeable.Merge M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] :
    AutoMergeAuth M S .global where
  authorize := checkGlobalRowAuth (defaultMergePermission M)
  updateMeta := withGlobalMeta [defaultMergePermission M]

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoMergeAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultMergePermission M) (Mergeable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultMergePermission M]

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoMergeAuth M S .user where
  authorize := checkUserRowAuth (defaultMergePermission M) (Mergeable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultMergePermission M]

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoMergeAuth M S .tenantUser where
  authorize := checkTenantUserRowAuth (defaultMergePermission M) (Mergeable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultMergePermission M]

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Mergeable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoMergeAuth M S scope] :
    MergeAuthorizer S M where
  authorize := AutoMergeAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoMergeAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `PUT` `HTTP.Route` for a `Mergeable` model `M`. -/
public def globalMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let base := publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalMergeAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PUT` `HTTP.Route` for a tenant-guarded `Mergeable` model `M`. -/
public def tenantMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let base := publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantMergeAuth M base (permission? := permission)

/-! ### Deleteable Permissions -/

/-- Default delete permission for a `Deleteable` model `M` (e.g. `Invoice` → `invoice:delete`). -/
public def defaultDeletePermission (M : Type) [Deleteable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Deleteable.entityName M).toLower "delete"

/-- Attach post-validation global delete authorization to a `Deleteable` route. -/
public def withGlobalDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped delete authorization to a `Deleteable` route. -/
public def withTenantDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Deleteable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation user-scoped delete authorization to a `Deleteable` route. -/
public def withUserDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route
    (checkUserRowAuth perm (Deleteable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Attach post-validation composite tenant+user delete authorization to a `Deleteable` route. -/
public def withTenantUserDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route
    (checkTenantUserRowAuth perm (Deleteable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta [perm])

/-- Typeclass dispatching `UserService` delete authorization based on `GuardScope`. -/
public class AutoDeleteAuth (M : Type) [Deleteable M] (S : Type) (scope : GuardScope) where
  authorize : S → Array (Deleteable.Delete M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] :
    AutoDeleteAuth M S .global where
  authorize := checkGlobalRowAuth (defaultDeletePermission M)
  updateMeta := withGlobalMeta [defaultDeletePermission M]

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoDeleteAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultDeletePermission M) (Deleteable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultDeletePermission M]

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoDeleteAuth M S .user where
  authorize := checkUserRowAuth (defaultDeletePermission M) (Deleteable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultDeletePermission M]

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoDeleteAuth M S .tenantUser where
  authorize := checkTenantUserRowAuth (defaultDeletePermission M) (Deleteable.extractWriteGuardJson? (M := M))
  updateMeta := withScopedMeta [defaultDeletePermission M]

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Deleteable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoDeleteAuth M S scope] :
    DeleteAuthorizer S M where
  authorize := AutoDeleteAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoDeleteAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`. -/
public def globalDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let base := publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalDeleteAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `DELETE` `HTTP.Route` for a tenant-guarded `Deleteable` model `M`. -/
public def tenantDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S) :=
  let base := publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantDeleteAuth M base (permission? := permission)

end AppFrame.UserService.Permissions
