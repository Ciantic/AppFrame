module

public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Insertable.HTTP
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.Repository.Insertable.Permissions

open AppFrame.Repository.Insertable
open AppFrame.UserService.Permissions

/-- Default insert permission for an `Insertable` model `M` (e.g. `Invoice` → `invoice:insert`). -/
public def defaultInsertPermission (M : Type) [Insertable M] : AppFrame.UserService.Permission :=
  AppFrame.UserService.Permission.of (Insertable.entityName M).toLower "insert"

/-- Extract all owner `TenantId`s referenced across a batch of `Insertable.Insert M` records,
returning `none` if any record in the batch has no owner tenant (requiring global permission). -/
public def extractBatchTenantIds? (M : Type) [Insertable M]
    (inserts : Array (Insertable.Insert M)) : Option OwnerTenantSet :=
  inserts.foldl (init := some OwnerTenantSet.empty) fun acc? item => do
    let acc ← acc?
    let j ← Insertable.extractOwnerTenantJson? (M := M) item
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

/-- Typeclass dispatching automatic insert route authorization based on `InsertOwnership M scope`:
`.global` requires `[FromState S Principal]`, while `.tenant` also requires `[TenantPermissionChecker S]`. -/
public class AutoInsertAuth (M : Type) [Insertable M] (S : Type) (scope : InsertOwnershipScope) where
  wrap :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) →
    Option AppFrame.UserService.Permission →
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S)

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] :
    AutoInsertAuth M S .global where
  wrap route permission? :=
    withGlobalInsertAuth M route (permission? := permission?)

public instance {M S : Type} [Insertable M]
    [AppFrame.State.FromState S Principal] [TenantPermissionChecker S] :
    AutoInsertAuth M S .tenant where
  wrap route permission? :=
    withTenantInsertAuth M route (permission? := permission?)

/-- Build an authenticated composable `POST` `HTTP.Route` for an `Insertable` model `M`,
automatically choosing tenant-scoped or global authorization from `InsertOwnership M scope`.
For explicit auth mode selection, see `globalInsertRoute`, `tenantInsertRoute`, or
`AppFrame.Repository.Insertable.HTTP.publicInsertRoute`. -/
public def insertRoute (M : Type) (path : String)
    {S : Type} {scope : InsertOwnershipScope}
    [Insertable M] [InsertOwnership M scope]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AutoInsertAuth M S scope]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (permission : Option AppFrame.UserService.Permission := none)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let base := AppFrame.Repository.Insertable.HTTP.publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AutoInsertAuth.wrap (M := M) (S := S) (scope := scope) base permission

/-- Build a globally-authenticated composable `POST` `HTTP.Route` for an `Insertable` model `M`
(requires `[FromState S Principal]` and global `{entity}:insert`, even on tenant-scoped models). -/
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
  let base := AppFrame.Repository.Insertable.HTTP.publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withGlobalInsertAuth M base (permission? := permission)

/-- Build a tenant-scoped composable `POST` `HTTP.Route` for a tenant-owned `Insertable` model `M`.
Requires `InsertOwnership M .tenant`, `[FromState S Principal]`, and `[TenantPermissionChecker S]`. -/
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
  let base := AppFrame.Repository.Insertable.HTTP.publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  withTenantInsertAuth M base (permission? := permission)

end AppFrame.Repository.Insertable.Permissions
