module

public import AppFrame.Runner.State.Core
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace UserService.Permissions

/-- Authenticated caller identity and global permissions. -/
public structure Principal where
  userId : UserService.UserId
  userName : Option String := none
  permissions : Array UserService.Permission := #[]
  deriving Repr, BEq

/-- Check whether `p` holds a global permission. -/
public def Principal.hasPermission (p : Principal) (perm : UserService.Permission) : Bool :=
  p.permissions.contains perm

/-- Check whether `p` holds all global permissions in `perms`. -/
public def Principal.hasAllPermissions (p : Principal) (perms : List UserService.Permission) : Bool :=
  perms.all p.hasPermission

/-- Typeclass extracting the `UserService.TenantId` values touched by a value `α`. -/
public class HasTenants (α : Type) where
  tenantIds : α → List UserService.TenantId

public instance : HasTenants UserService.TenantId where
  tenantIds t := [t]

public instance {α : Type} [HasTenants α] : HasTenants (Array α) where
  tenantIds xs := xs.toList.flatMap HasTenants.tenantIds

public instance {α : Type} [HasTenants α] : HasTenants (List α) where
  tenantIds xs := xs.flatMap HasTenants.tenantIds

public instance {α : Type} [HasTenants α] : HasTenants (Option α) where
  tenantIds
    | some x => HasTenants.tenantIds x
    | none => []

/-- Concrete tenant-scoped permission checker value for application state `S`. -/
public structure TenantChecker where
  hasPermission : Principal → UserService.TenantId → UserService.Permission → IO Bool

/-- Typeclass for checking whether `Principal` holds a permission in a `UserService.TenantId`. -/
public class TenantPermissionChecker (S : Type) where
  hasTenantPermission : S → Principal → UserService.TenantId → UserService.Permission → IO Bool

public instance (priority := low) {S : Type} [State.FromState S TenantChecker] :
    TenantPermissionChecker S where
  hasTenantPermission s principal tenantId perm :=
    (State.FromState.fromState s : TenantChecker).hasPermission principal tenantId perm

private def dedup [BEq α] (xs : List α) : List α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc ++ [x]) []

/-- Check whether `principal` has `perm` globally or in `tenantId`. -/
public def checkTenantPermission {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantId : UserService.TenantId) (perm : UserService.Permission) : IO Bool := do
  if principal.hasPermission perm then
    return true
  TenantPermissionChecker.hasTenantPermission state principal tenantId perm

/-- Check whether `principal` has every permission in `perms` globally or across all `tenantIds`.
Global permissions satisfy all tenants without invoking `TenantPermissionChecker`.
If any permission is not global and `tenantIds` is empty, returns `false` (fail-closed). -/
public def checkTenantPermissions {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantIds : List UserService.TenantId) (perms : List UserService.Permission) :
    IO Bool := do
  let missing := perms.filter (fun p => !principal.hasPermission p)
  if missing.isEmpty then
    return true
  let uniqueTenants := dedup tenantIds
  if uniqueTenants.isEmpty then
    return false
  for tid in uniqueTenants do
    for perm in missing do
      let allowed ← TenantPermissionChecker.hasTenantPermission state principal tid perm
      if !allowed then
        return false
  return true

end UserService.Permissions
