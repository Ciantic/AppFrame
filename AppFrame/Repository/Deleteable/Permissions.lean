module

public import AppFrame.Repository.Deleteable
public import AppFrame.Repository.Deleteable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Deleteable.Permissions

open AppFrame.Repository.Deleteable
open AppFrame.UserService.Permissions

/-- Default delete permission for a `Deleteable` model `M` (e.g. `Invoice` → `invoice:delete`). -/
public def defaultDeletePermission (M : Type) [Deleteable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Deleteable.entityName M).toLower "delete"

/-- Extract all owner `TenantId`s referenced across a batch of `Deleteable.Delete M` records,
returning `none` if any record in the batch has no owner tenant (requiring global permission). -/
public def extractBatchTenantIds? (M : Type) [Deleteable M]
    (items : Array (Deleteable.Delete M)) : Option OwnerTenantSet :=
  items.foldl (init := some OwnerTenantSet.empty) fun acc? item => do
    let acc ← acc?
    let j ← Deleteable.extractOwnerTenantJson? (M := M) item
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

/-- Attach post-validation global delete authorization to a `Deleteable` route.
Requires the caller to hold `{entity}:delete` (or `permission?`) globally. -/
public def withGlobalDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let principal : Principal := AppFrame.State.FromState.fromState w.inner
      if principal.hasPermission perm then
        next w req
      else
        return forbiddenResponse)
      |>.withMeta (addPermMeta perm)
      |>.withErrors ForbiddenError
  route.withAfterValidation mw

/-- Attach post-validation tenant-scoped delete authorization to a `Deleteable` route.
If the caller holds `{entity}:delete` globally, cross-tenant batches are allowed. Otherwise,
every tenant referenced in the batch is checked via `TenantPermissionChecker`. -/
public def withTenantDeleteAuth (M : Type) [Deleteable M]
    {S : Type} [AppFrame.State.FromState S Principal] [TenantPermissionChecker S]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S))
    (permission? : Option AppFrame.UserService.Permission := none) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let perm := permission?.getD (defaultDeletePermission M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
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

/-- Typeclass dispatching automatic delete route authorization based on `DeleteOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires `[TenantPermissionChecker S]`. -/
public class AutoDeleteAuth (M : Type) [Deleteable M] (S : Type) (scope : DeleteOwnershipScope) where
  wrap :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) →
    Option AppFrame.UserService.Permission →
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S)

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] :
    AutoDeleteAuth M S .global where
  wrap route permission? :=
    withGlobalDeleteAuth M route (permission? := permission?)

public instance {M S : Type} [Deleteable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoDeleteAuth M S .tenant where
  wrap route permission? :=
    withTenantDeleteAuth M route (permission? := permission?)

/-- Build an authenticated composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`,
automatically choosing tenant-scoped or global authorization from `DeleteOwnership M scope`.
For explicit auth mode selection, see `globalDeleteRoute`, `tenantDeleteRoute`, or
`AppFrame.Repository.Deleteable.HTTP.publicDeleteRoute`. -/
public def deleteRoute (M : Type) (path : String)
    {S : Type} {scope : DeleteOwnershipScope}
    [Deleteable M] [DeleteOwnership M scope]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AutoDeleteAuth M S scope]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let base := AppFrame.Repository.Deleteable.HTTP.publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AutoDeleteAuth.wrap (M := M) (S := S) (scope := scope) base permission

/-- Build a globally-authenticated composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`
(requires `[FromState S Principal]` and global `{entity}:delete`, even on tenant-scoped models). -/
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
  let base := AppFrame.Repository.Deleteable.HTTP.publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalDeleteAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `DELETE` `HTTP.Route` for a tenant-owned `Deleteable` model `M`.
Requires `DeleteOwnership M .tenant`, `[FromState S Principal]`, and `[TenantPermissionChecker S]`. -/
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
  let base := AppFrame.Repository.Deleteable.HTTP.publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantDeleteAuth M base (permission? := permission)

end AppFrame.Repository.Deleteable.Permissions
