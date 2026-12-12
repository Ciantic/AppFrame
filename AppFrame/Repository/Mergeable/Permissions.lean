module

public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Mergeable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Mergeable.Permissions

open AppFrame.Repository.Mergeable
open AppFrame.UserService.Permissions

/-- Default merge permission for a `Mergeable` model `M` (e.g. `Invoice` → `invoice:merge`). -/
public def defaultMergePermission (M : Type) [Mergeable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Mergeable.entityName M).toLower "merge"

/-- Extract all owner `TenantId`s referenced across a batch of `Mergeable.Merge M` records,
returning `none` if any record in the batch has no owner tenant (requiring global permission). -/
public def extractBatchTenantIds? (M : Type) [Mergeable M]
    (merges : Array (Mergeable.Merge M)) : Option OwnerTenantSet :=
  merges.foldl (init := some OwnerTenantSet.empty) fun acc? item => do
    let acc ← acc?
    let j ← Mergeable.extractOwnerTenantJson? (M := M) item
    match (Lean.fromJson? j : Except String AppFrame.UserService.TenantId) with
    | .ok tid => some (acc ++ OwnerTenantSet.singleton tid)
    | .error _ => none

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

/-- Attach post-validation global merge authorization to a `Mergeable` route.
Requires the caller to hold `{entity}:merge` (or `permission?`) globally. -/
public def withGlobalMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      if principal.hasPermission perm then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Attach post-validation tenant-scoped merge authorization to a `Mergeable` route.
If the caller holds `{entity}:merge` globally, cross-tenant batches are allowed. Otherwise,
every tenant referenced in the batch is checked via `TenantPermissionChecker`. -/
public def withTenantMergeAuth (M : Type) [Mergeable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let perm := permission?.getD (defaultMergePermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      let allowed ← match extractBatchTenantIds? M w.ctx.val with
        | none => pure (principal.hasPermission perm)
        | some tenants => checkTenantPermissions w.inner principal tenants [perm]
      if allowed then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addTenantPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Typeclass dispatching automatic merge route authorization based on `MergeOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires `[TenantPermissionChecker S]`. -/
public class AutoMergeAuth (M : Type) [Mergeable M] (S : Type) (scope : MergeOwnershipScope) where
  wrap :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) →
    Option AppFrame.UserService.Permission →
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S)

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] :
    AutoMergeAuth M S .global where
  wrap route permission? :=
    withGlobalMergeAuth M route (permission? := permission?)

public instance {M S : Type} [Mergeable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoMergeAuth M S .tenant where
  wrap route permission? :=
    withTenantMergeAuth M route (permission? := permission?)

/-- Build an authenticated composable `PUT` `HTTP.Route` for a `Mergeable` model `M`,
automatically choosing tenant-scoped or global authorization from `MergeOwnership M scope`.
For explicit auth mode selection, see `globalMergeRoute`, `tenantMergeRoute`, or
`AppFrame.Repository.Mergeable.HTTP.publicMergeRoute`. -/
public def mergeRoute (M : Type) (path : String)
    {S : Type} {scope : MergeOwnershipScope}
    [Mergeable M] [MergeOwnership M scope]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AutoMergeAuth M S scope]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let base := AppFrame.Repository.Mergeable.HTTP.publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AutoMergeAuth.wrap (M := M) (S := S) (scope := scope) base permission

/-- Build a globally-authenticated composable `PUT` `HTTP.Route` for a `Mergeable` model `M`
(requires `[FromState S Principal]` and global `{entity}:merge`, even on tenant-scoped models). -/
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
  let base := AppFrame.Repository.Mergeable.HTTP.publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalMergeAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PUT` `HTTP.Route` for a tenant-owned `Mergeable` model `M`.
Requires `MergeOwnership M .tenant`, `[FromState S Principal]`, and `[TenantPermissionChecker S]`. -/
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
  let base := AppFrame.Repository.Mergeable.HTTP.publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantMergeAuth M base (permission? := permission)

end AppFrame.Repository.Mergeable.Permissions
