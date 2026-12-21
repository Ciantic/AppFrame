module

import Std.Data.HashSet

public import AppFrame.Repository.Api
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.Api

namespace AppFrame.UserService.Permissions

open AppFrame.Sql (PlanError Dialect WriteGuards)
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

public def withScopedMeta (keys : List Lean.Name) (perms : List AppFrame.UserService.Permission)
    (m : AppFrame.Api.RouteMeta) : AppFrame.Api.RouteMeta :=
  let m := { m with databaseKeys := keys ++ m.databaseKeys }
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

private def rowCheck (scope : GuardScope) (perm : Permission)
    (guardValue : String → Option Lean.Json) : Except String ScopedPermission := do
  let tenant? ← if scope == .tenant || scope == .tenantUser then
      (guardValue "tenantId").mapM (Lean.fromJson? (α := TenantId))
    else pure none
  let user? ← if scope == .user || scope == .tenantUser then
      (guardValue "userId").mapM (Lean.fromJson? (α := UserId))
    else pure none
  -- A partial key does not establish ownership of a composite row.
  return match scope, tenant?, user? with
    | .tenant, some tid, _ => .tenant tid perm
    | .user, _, some uid => .user uid perm
    | .tenantUser, some tid, some uid => .tenantUser tid uid perm
    | _, _, _ => .global perm

public def checkScopedRows {S R : Type}
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (scope : GuardScope) (perm : Permission) (extract : R → String → Option Lean.Json)
    (state : S) (items : Array R) : IO (Except AppFrame.Api.Response Unit) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  if items.isEmpty then return ← checkGlobalRowAuth perm state items
  let .ok checks := items.mapM (fun item => rowCheck (scope := scope) (perm := perm) (guardValue := extract item))
    | return .error forbiddenResponse
  if ← checkScopedPermissions (state := state) (principal := principal) (checks := checks) then
    return .ok ()
  return .error forbiddenResponse

/-- All four mutation types supply a guard extractor. Only scoped models need a checker. -/
public class RowAuth (S : Type) (scope : GuardScope) where
  databaseKeys : List Lean.Name := []
  authorize : {R : Type} → Permission → (R → String → Option Lean.Json) → S → Array R →
    IO (Except AppFrame.Api.Response Unit)

public instance {S : Type} [AppFrame.State.FromState S Principal] : RowAuth S .global where
  authorize perm _ := checkGlobalRowAuth perm

public instance {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    RowAuth S .tenant where
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  authorize := checkScopedRows .tenant

public instance {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    RowAuth S .user where
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  authorize := checkScopedRows .user

public instance {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    RowAuth S .tenantUser where
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  authorize := checkScopedRows .tenantUser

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

private structure QueryRequirements where
  all : List Permission
  globalOnly : List Permission := []

private def guardColumns (columns : List ColMeta) : List String :=
  columns.filter (·.isWriteGuard) |>.map (·.name)

/-- Every edge on a scoped path must carry the same guards. Once a path loses a
guard, descendants cannot recover the root's scope. -/
private partial def collectIncludePerms (graph : QueryGraph) (tableName : String)
    (guards : List String) (includes : List (String × RawInclude))
    (acc : QueryRequirements) : Option QueryRequirements := do
  let mut result := acc
  for (relName, inc) in includes do
    let rel ← graph.findRelation? tableName relName
    let dst ← graph.findTable? rel.dstTable
    let target := guardColumns dst.columns
    let preservesScope := !guards.isEmpty && target.length == guards.length &&
      guards.all fun col => target.contains col && rel.joinColumns.contains (col, col)
    let perms := resolveQueryPermissions dst.entityName dst.queryPermissions
    let next : QueryRequirements := {
      all := appendUniquePerms result.all perms
      globalOnly := if preservesScope then result.globalOnly else appendUniquePerms result.globalOnly perms
    }
    let nested := match inc with
      | .ref _ children => children
      | .many q => q.includes
    result ← collectIncludePerms (graph := graph) (tableName := dst.source.name)
      (guards := if preservesScope then guards else []) (includes := nested) (acc := next)
  return result

private def queryRequirements {M : Type} [Queryable M] (graph : QueryGraph)
    (q : Query M) (root : List Permission) : Option QueryRequirements :=
  collectIncludePerms (graph := graph) (tableName := (Queryable.source M).name)
    (guards := guardColumns (Queryable.columns M)) (includes := q.raw.includes)
    (acc := { all := appendUniquePerms [] root })

/-- Permission names for a validated query, including all targets. -/
public def collectRequiredQueryPermissions (M : Type) [Queryable M] (graph : QueryGraph)
    (q : Query M) : Option (List Permission) :=
  queryRequirements (graph := graph) (q := q) (root := defaultQueryPermissions M) |>.map (·.all)

/-- Ambiguous or absent constraints never establish a scoped grant. -/
public def extractTopLevelTenantIds (M : Type) [Queryable M] (q : Query M) : OwnerTenantSet :=
  let ids := (q.filterValues TenantId "tenantId").toOption.join.getD #[]
  OwnerTenantSet.ofList ids.toList

public def authorizeGlobalQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (graph : QueryGraph) (rootPerms : List Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let some required := queryRequirements (graph := graph) (q := q) (root := rootPerms)
    | return .error forbiddenResponse
  if principal.hasAllPermissions (required.all.map ScopedPermission.global) then return .ok q
  return .error forbiddenResponse

public def authorizeScopedQuery (M : Type) [Queryable M]
    {S : Type} [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S]
    (scope : GuardScope) (graph : QueryGraph) (rootPerms : List Permission)
    (state : S) (q : Query M) : IO (Except AppFrame.Api.Response (Query M)) := do
  let principal : Principal := AppFrame.State.FromState.fromState state
  let some required := queryRequirements (graph := graph) (q := q) (root := rootPerms)
    | return .error forbiddenResponse
  if !principal.hasAllPermissions (required.globalOnly.map ScopedPermission.global) then
    return .error forbiddenResponse
  let missing := required.all.filter fun perm => !principal.hasPermission (.global perm)
  if missing.isEmpty then return .ok q
  let tenants := extractTopLevelTenantIds M q
  if scope == .tenant then
    if ← checkTenantPermissions (state := state) (principal := principal)
        (ownerTenants := tenants) (perms := missing) then return .ok q
    return .error forbiddenResponse
  let some users := (q.filterValues UserId "userId").toOption.join | return .error forbiddenResponse
  if users.isEmpty || scope == .global || (scope == .tenantUser && tenants.isEmpty) then
    return .error forbiddenResponse
  -- Check one user at a time to avoid materializing a potentially large Cartesian product.
  for uid in Std.HashSet.ofArray users do
    let checks := if scope == .user then missing.map (ScopedPermission.user uid)
      else tenants.toList.flatMap fun tid => missing.map (ScopedPermission.tenantUser tid uid)
    unless ← checkScopedPermissions (state := state) (principal := principal) (checks := checks.toArray) do
      return .error forbiddenResponse
  return .ok q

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
    [WriteGuards M ["tenantId"]] [WriteGuardsFilterable M]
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
    (fun state q => authorizeScopedQuery M .tenant effectiveGraph rootPerms state q)
    (updateMeta := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) rootPerms)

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
    authorizeScopedQuery M .tenant ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoQueryAuth M S .user where
  authorize state ctx :=
    authorizeScopedQuery M .user ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) (defaultQueryPermissions M)

public instance {M S : Type} [Queryable M] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal] [ScopedPermissionChecker S] :
    AutoQueryAuth M S .tenantUser where
  authorize state ctx :=
    authorizeScopedQuery M .tenantUser ctx.graph (defaultQueryPermissions M) state ctx.query
  updateMeta _ := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) (defaultQueryPermissions M)

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Queryable M] [WriteGuards M guards] [GuardScopeOf guards scope] [AutoQueryAuth M S scope] :
    QueryAuthorizer S M where
  authorize := AutoQueryAuth.authorize (M := M) (S := S) (scope := scope)
  updateMeta := AutoQueryAuth.updateMeta (M := M) (S := S) (scope := scope)

/-- Build a globally-authenticated composable `GET` `HTTP.Route` for a `Queryable` model `M`. -/
public def globalQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.State.FromState S Principal]
    (database : RouteDatabase S)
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
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)) := do
  let base ← publicQueryRoute M path
    (database := database)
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
  return withGlobalQueryAuth M base (graph? := graph) (permission? := permission)

/-- Build a tenant-scoped composable `GET` `HTTP.Route` for a tenant-guarded `Queryable` model `M`. -/
public def tenantQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [WriteGuards M ["tenantId"]] [WriteGuardsFilterable M]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (database : RouteDatabase S)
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
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)) := do
  let base ← publicQueryRoute M path
    (database := database)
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
  return withTenantQueryAuth M base (graph? := graph) (permission? := permission)

/-! ### Insertable Permissions -/

/-- Default insert permission for an `Insertable` model `M` (e.g. `Invoice` → `invoice:insert`). -/
public def defaultInsertPermission (M : Type) [Insertable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Insertable.entityName M).toLower "insert"

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Insertable M] [WriteGuards M guards] [GuardScopeOf guards scope] [RowAuth S scope] :
    InsertAuthorizer S M where
  authorize := RowAuth.authorize (scope := scope) (defaultInsertPermission M)
    (Insertable.extractWriteGuardJson? (M := M))
  updateMeta := (if scope.isScoped then withScopedMeta (RowAuth.databaseKeys (S := S) (scope := scope)) else withGlobalMeta) [defaultInsertPermission M]

/-- Build a globally-authenticated composable `POST` `HTTP.Route` for an `Insertable` model `M`. -/
public def globalInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S)) := do
  let base ← publicInsertRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultInsertPermission M)
  return authorizeRows base (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Build a tenant-scoped composable `POST` `HTTP.Route` for a tenant-guarded `Insertable` model `M`. -/
public def tenantInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S)) := do
  let base ← publicInsertRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultInsertPermission M)
  return authorizeRows base
    (checkScopedRows (scope := .tenant) (perm := perm) (extract := Insertable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) [perm])

/-! ### Patchable Permissions -/

/-- Default patch permission for a `Patchable` model `M` (e.g. `Invoice` → `invoice:patch`). -/
public def defaultPatchPermission (M : Type) [Patchable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Patchable.entityName M).toLower "patch"

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Patchable M] [WriteGuards M guards] [GuardScopeOf guards scope] [RowAuth S scope] :
    PatchAuthorizer S M where
  authorize := RowAuth.authorize (scope := scope) (defaultPatchPermission M)
    (Patchable.extractWriteGuardJson? (M := M))
  updateMeta := (if scope.isScoped then withScopedMeta (RowAuth.databaseKeys (S := S) (scope := scope)) else withGlobalMeta) [defaultPatchPermission M]

/-- Build a globally-authenticated composable `PATCH` `HTTP.Route` for a `Patchable` model `M`. -/
public def globalPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S)) := do
  let base ← publicPatchRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultPatchPermission M)
  return authorizeRows base (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Build a tenant-scoped composable `PATCH` `HTTP.Route` for a tenant-guarded `Patchable` model `M`. -/
public def tenantPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S)) := do
  let base ← publicPatchRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultPatchPermission M)
  return authorizeRows base
    (checkScopedRows (scope := .tenant) (perm := perm) (extract := Patchable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) [perm])

/-! ### Mergeable Permissions -/

/-- Default merge permission for a `Mergeable` model `M` (e.g. `Invoice` → `invoice:merge`). -/
public def defaultMergePermission (M : Type) [Mergeable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Mergeable.entityName M).toLower "merge"

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Mergeable M] [WriteGuards M guards] [GuardScopeOf guards scope] [RowAuth S scope] :
    MergeAuthorizer S M where
  authorize := RowAuth.authorize (scope := scope) (defaultMergePermission M)
    (Mergeable.extractWriteGuardJson? (M := M))
  updateMeta := (if scope.isScoped then withScopedMeta (RowAuth.databaseKeys (S := S) (scope := scope)) else withGlobalMeta) [defaultMergePermission M]

/-- Build a globally-authenticated composable `PUT` `HTTP.Route` for a `Mergeable` model `M`. -/
public def globalMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S)) := do
  let base ← publicMergeRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultMergePermission M)
  return authorizeRows base (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Build a tenant-scoped composable `PUT` `HTTP.Route` for a tenant-guarded `Mergeable` model `M`. -/
public def tenantMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S)) := do
  let base ← publicMergeRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultMergePermission M)
  return authorizeRows base
    (checkScopedRows (scope := .tenant) (perm := perm) (extract := Mergeable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) [perm])

/-! ### Deleteable Permissions -/

/-- Default delete permission for a `Deleteable` model `M` (e.g. `Invoice` → `invoice:delete`). -/
public def defaultDeletePermission (M : Type) [Deleteable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Deleteable.entityName M).toLower "delete"

public instance (priority := low) {S M : Type} {guards : List String} {scope : GuardScope}
    [Deleteable M] [WriteGuards M guards] [GuardScopeOf guards scope] [RowAuth S scope] :
    DeleteAuthorizer S M where
  authorize := RowAuth.authorize (scope := scope) (defaultDeletePermission M)
    (Deleteable.extractWriteGuardJson? (M := M))
  updateMeta := (if scope.isScoped then withScopedMeta (RowAuth.databaseKeys (S := S) (scope := scope)) else withGlobalMeta) [defaultDeletePermission M]

/-- Build a globally-authenticated composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`. -/
public def globalDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S)) := do
  let base ← publicDeleteRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultDeletePermission M)
  return authorizeRows base (checkGlobalRowAuth perm) (updateMeta := withGlobalMeta [perm])

/-- Build a tenant-scoped composable `DELETE` `HTTP.Route` for a tenant-guarded `Deleteable` model `M`. -/
public def tenantDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [WriteGuards M ["tenantId"]]
    [AppFrame.State.FromState S Principal]
    [ScopedPermissionChecker S]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete M))) S)) := do
  let base ← publicDeleteRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  let perm := permission.getD (defaultDeletePermission M)
  return authorizeRows base
    (checkScopedRows (scope := .tenant) (perm := perm) (extract := Deleteable.extractWriteGuardJson? (M := M)))
    (updateMeta := withScopedMeta (ScopedPermissionChecker.databaseKeys (S := S)) [perm])

end AppFrame.UserService.Permissions
