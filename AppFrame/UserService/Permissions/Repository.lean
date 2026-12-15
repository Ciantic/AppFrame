module

public import AppFrame.Repository.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.UserService.Permissions

open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Queryable.HTTP
open AppFrame.Repository.Insertable
open AppFrame.Repository.Insertable.HTTP
open AppFrame.Repository.Patchable
open AppFrame.Repository.Patchable.HTTP
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Mergeable.HTTP
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Deleteable.HTTP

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
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  let next := perms.foldl (fun acc p => { acc with permissions := addPermValue p acc.permissions }) m
  next.addErrors (AppFrame.HTTP.HttpError.errorSpecs ForbiddenError)

public def withTenantMeta (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.HTTP.RouteMeta) : AppFrame.HTTP.RouteMeta :=
  let next := perms.foldl (fun acc p => { acc with tenantPermissions := addPermValue p acc.tenantPermissions }) m
  next.addErrors (AppFrame.HTTP.HttpError.errorSpecs ForbiddenError)

private def extractBatchTenantIdsWith {R : Type} (extractOwner : R → Option Lean.Json)
    (items : Array R) : Option OwnerTenantSet :=
  items.foldl (init := some OwnerTenantSet.empty) fun acc? item => do
    let acc ← acc?
    let j ← extractOwner item
    match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
    | .ok tid => some (acc ++ OwnerTenantSet.singleton tid)
    | .error _ => none

public def checkGlobalRowAuth {S R : Type} [AppFrame.State.FromState S Principal]
    (perm : AppFrame.UserService.Permission) (state : S) (_items : Array R) :
    IO (Except AppFrame.HTTP.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  if principal.hasPermission perm then
    return .ok ()
  else
    return .error forbiddenResponse

public def checkTenantRowAuth {S R : Type}
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (perm : AppFrame.UserService.Permission) (extractOwner : R → Option Lean.Json)
    (state : S) (items : Array R) : IO (Except AppFrame.HTTP.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let allowed ← match extractBatchTenantIdsWith extractOwner items with
    | none => pure (principal.hasPermission perm)
    | some tenants => checkTenantPermissions state principal tenants [perm]
  if allowed then
    return .ok ()
  else
    return .error forbiddenResponse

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

public def authorizeGlobalQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.HTTP.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  if principal.hasAllPermissions required then
    return .ok q
  else
    return .error forbiddenResponse

public def authorizeTenantQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (graph : QueryGraph) (rootPerms : List AppFrame.UserService.Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.HTTP.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let required := collectRequiredQueryPermissions M graph q (some rootPerms)
  let tenants := extractTopLevelTenantIds M q
  let allowed ← checkTenantPermissions state principal tenants required
  if allowed then
    return .ok q
  else
    return .error forbiddenResponse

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
  authorizeQuery route
    (fun state q => authorizeGlobalQuery M effectiveGraph rootPerms state q)
    (updateMeta := withGlobalMeta rootPerms)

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
  authorizeQuery route
    (fun state q => authorizeTenantQuery M effectiveGraph rootPerms state q)
    (updateMeta := withTenantMeta rootPerms)

/-- Typeclass dispatching `UserService` query route authorization based on `QueryOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires
`[TenantPermissionChecker S]` and `[TenantFilterable M]`. -/
public class AutoQueryAuth (M : Type) [Queryable M] (S : Type) (scope : QueryOwnershipScope) where
  authorize : S → QueryAuthContext M → IO (Except AppFrame.HTTP.Response (Query M))
  updateMeta : QueryGraph → AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta

public instance {M S : Type} [Queryable M]
    [AppFrame.State.FromState S Principal] :
    AutoQueryAuth M S .global where
  authorize state ctx :=
    authorizeGlobalQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withGlobalMeta (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [TenantFilterable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoQueryAuth M S .tenant where
  authorize state ctx :=
    authorizeTenantQuery M ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withTenantMeta (defaultQueryPermissions M)

public instance (priority := low) {S M : Type} {scope : QueryOwnershipScope}
    [Queryable M] [QueryOwnership M scope] [AutoQueryAuth M S scope] :
    QueryAuthorizer S M where
  authorize := AutoQueryAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoQueryAuth.updateMeta (M := M) (S := S) (scope := scope)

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
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped insert authorization to an `Insertable` route. -/
public def withTenantInsertAuth (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let perm := permission?.getD (defaultInsertPermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Insertable.extractOwnerTenantJson? (M := M)))
    (updateMeta := withTenantMeta [perm])

/-- Typeclass dispatching `UserService` insert authorization based on `InsertOwnership M scope`. -/
public class AutoInsertAuth (M : Type) [Insertable M] (S : Type) (scope : InsertOwnershipScope) where
  authorize : S → Array (Insertable.Insert M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] :
    AutoInsertAuth M S .global where
  authorize := checkGlobalRowAuth (defaultInsertPermission M)
  updateMeta := withGlobalMeta [defaultInsertPermission M]

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoInsertAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultInsertPermission M) (Insertable.extractOwnerTenantJson? (M := M))
  updateMeta := withTenantMeta [defaultInsertPermission M]

public instance (priority := low) {S M : Type} {scope : InsertOwnershipScope}
    [Insertable M] [InsertOwnership M scope] [AutoInsertAuth M S scope] :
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let base := publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalInsertAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `POST` `HTTP.Route` for a tenant-owned `Insertable` model `M`. -/
public def tenantInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [InsertOwnership M .tenant]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [TenantPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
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
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped patch authorization to a `Patchable` route. -/
public def withTenantPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Patchable.extractOwnerTenantJson? (M := M)))
    (updateMeta := withTenantMeta [perm])

/-- Typeclass dispatching `UserService` patch authorization based on `PatchOwnership M scope`. -/
public class AutoPatchAuth (M : Type) [Patchable M] (S : Type) (scope : PatchOwnershipScope) where
  authorize : S → Array (Patchable.Patch M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] :
    AutoPatchAuth M S .global where
  authorize := checkGlobalRowAuth (defaultPatchPermission M)
  updateMeta := withGlobalMeta [defaultPatchPermission M]

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoPatchAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultPatchPermission M) (Patchable.extractOwnerTenantJson? (M := M))
  updateMeta := withTenantMeta [defaultPatchPermission M]

public instance (priority := low) {S M : Type} {scope : PatchOwnershipScope}
    [Patchable M] [PatchOwnership M scope] [AutoPatchAuth M S scope] :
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let base := publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalPatchAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PATCH` `HTTP.Route` for a tenant-owned `Patchable` model `M`. -/
public def tenantPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [PatchOwnership M .tenant]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [TenantPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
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
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped merge authorization to a `Mergeable` route. -/
public def withTenantMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Mergeable.extractOwnerTenantJson? (M := M)))
    (updateMeta := withTenantMeta [perm])

/-- Typeclass dispatching `UserService` merge authorization based on `MergeOwnership M scope`. -/
public class AutoMergeAuth (M : Type) [Mergeable M] (S : Type) (scope : MergeOwnershipScope) where
  authorize : S → Array (Mergeable.Merge M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] :
    AutoMergeAuth M S .global where
  authorize := checkGlobalRowAuth (defaultMergePermission M)
  updateMeta := withGlobalMeta [defaultMergePermission M]

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoMergeAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultMergePermission M) (Mergeable.extractOwnerTenantJson? (M := M))
  updateMeta := withTenantMeta [defaultMergePermission M]

public instance (priority := low) {S M : Type} {scope : MergeOwnershipScope}
    [Mergeable M] [MergeOwnership M scope] [AutoMergeAuth M S scope] :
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let base := publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalMergeAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PUT` `HTTP.Route` for a tenant-owned `Mergeable` model `M`. -/
public def tenantMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [MergeOwnership M .tenant]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [TenantPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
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
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Attach post-validation tenant-scoped delete authorization to a `Deleteable` route. -/
public def withTenantDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  authorizeRows route
    (checkTenantRowAuth perm (Deleteable.extractOwnerTenantJson? (M := M)))
    (updateMeta := withTenantMeta [perm])

/-- Typeclass dispatching `UserService` delete authorization based on `DeleteOwnership M scope`. -/
public class AutoDeleteAuth (M : Type) [Deleteable M] (S : Type) (scope : DeleteOwnershipScope) where
  authorize : S → Array (Deleteable.Delete M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] :
    AutoDeleteAuth M S .global where
  authorize := checkGlobalRowAuth (defaultDeletePermission M)
  updateMeta := withGlobalMeta [defaultDeletePermission M]

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoDeleteAuth M S .tenant where
  authorize := checkTenantRowAuth (defaultDeletePermission M) (Deleteable.extractOwnerTenantJson? (M := M))
  updateMeta := withTenantMeta [defaultDeletePermission M]

public instance (priority := low) {S M : Type} {scope : DeleteOwnershipScope}
    [Deleteable M] [DeleteOwnership M scope] [AutoDeleteAuth M S scope] :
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let base := publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalDeleteAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `DELETE` `HTTP.Route` for a tenant-owned `Deleteable` model `M`. -/
public def tenantDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [DeleteOwnership M .tenant]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.State.FromState S Principal]
    [TenantPermissionChecker S]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let base := publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantDeleteAuth M base (permission? := permission)

end AppFrame.UserService.Permissions