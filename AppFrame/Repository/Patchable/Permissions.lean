module

public import AppFrame.Repository.Patchable
public import AppFrame.Repository.Patchable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Patchable.Permissions

open AppFrame.Repository.Patchable
open AppFrame.UserService.Permissions

/-- Default patch permission for a `Patchable` model `M` (e.g. `Invoice` → `invoice:patch`). -/
public def defaultPatchPermission (M : Type) [Patchable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Patchable.entityName M).toLower "patch"

/-- Extract all owner `TenantId`s referenced across a batch of `Patchable.Patch M` records,
returning `none` if any record in the batch has no owner tenant (requiring global permission). -/
public def extractBatchTenantIds? (M : Type) [Patchable M]
    (patches : Array (Patchable.Patch M)) : Option OwnerTenantSet :=
  patches.foldl (init := some OwnerTenantSet.empty) fun acc? item => do
    let acc ← acc?
    let j ← Patchable.extractOwnerTenantJson? (M := M) item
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

/-- Attach post-validation global patch authorization to a `Patchable` route.
Requires the caller to hold `{entity}:patch` (or `permission?`) globally. -/
public def withGlobalPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      if principal.hasPermission perm then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Attach post-validation tenant-scoped patch authorization to a `Patchable` route.
If the caller holds `{entity}:patch` globally, cross-tenant batches are allowed. Otherwise,
every tenant referenced in the batch is checked via `TenantPermissionChecker`. -/
public def withTenantPatchAuth (M : Type) [Patchable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let perm := permission?.getD (defaultPatchPermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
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

/-- Typeclass dispatching automatic patch route authorization based on `PatchOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires `[TenantPermissionChecker S]`. -/
public class AutoPatchAuth (M : Type) [Patchable M] (S : Type) (scope : PatchOwnershipScope) where
  wrap :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) →
    Option AppFrame.UserService.Permission →
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S)

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] :
    AutoPatchAuth M S .global where
  wrap route permission? :=
    withGlobalPatchAuth M route (permission? := permission?)

public instance {M S : Type} [Patchable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoPatchAuth M S .tenant where
  wrap route permission? :=
    withTenantPatchAuth M route (permission? := permission?)

/-- Build an authenticated composable `PATCH` `HTTP.Route` for a `Patchable` model `M`,
automatically choosing tenant-scoped or global authorization from `PatchOwnership M scope`.
For explicit auth mode selection, see `globalPatchRoute`, `tenantPatchRoute`, or
`AppFrame.Repository.Patchable.HTTP.publicPatchRoute`. -/
public def patchRoute (M : Type) (path : String)
    {S : Type} {scope : PatchOwnershipScope}
    [Patchable M] [PatchOwnership M scope]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AutoPatchAuth M S scope]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let base := AppFrame.Repository.Patchable.HTTP.publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AutoPatchAuth.wrap (M := M) (S := S) (scope := scope) base permission

/-- Build a globally-authenticated composable `PATCH` `HTTP.Route` for a `Patchable` model `M`
(requires `[FromState S Principal]` and global `{entity}:patch`, even on tenant-scoped models). -/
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
  let base := AppFrame.Repository.Patchable.HTTP.publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalPatchAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `PATCH` `HTTP.Route` for a tenant-owned `Patchable` model `M`.
Requires `PatchOwnership M .tenant`, `[FromState S Principal]`, and `[TenantPermissionChecker S]`. -/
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
  let base := AppFrame.Repository.Patchable.HTTP.publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantPatchAuth M base (permission? := permission)

end AppFrame.Repository.Patchable.Permissions
