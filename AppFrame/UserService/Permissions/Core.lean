module

public import AppFrame.Runner.State.Core
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace UserService.Permissions

/-- Standard action name for patch endpoints. -/
public def patchAction : String := "patch"

/-- Standard action name for insert endpoints. -/
public def insertAction : String := "insert"

/-- Standard action name for query endpoints. -/
public def queryAction : String := "query"

/-- Normalize an entity name, action, or permission string by trimming and lowercasing. -/
public def normalize (value : String) : String :=
  value.trimAscii.toString.toLower

/-- Construct a `{entity}:{action}` permission name. -/
public def forEntity (entity action : String) : String :=
  s!"{normalize entity}:{normalize action}"

/-- Construct the patch permission `{entity}:patch`. -/
public def patch (entity : String) : String :=
  forEntity entity patchAction

/-- Construct the insert permission `{entity}:insert`. -/
public def insert (entity : String) : String :=
  forEntity entity insertAction

/-- Construct the query permission `{entity}:query`. -/
public def query (entity : String) : String :=
  forEntity entity queryAction

/-- Check whether `value` follows the `{entity}:{action}` permission naming convention. -/
public def isPermissionName (value : String) : Bool :=
  match value.trimAscii.toString.splitOn ":" with
  | [entity, action] => !entity.trimAscii.isEmpty && !action.trimAscii.isEmpty
  | _ => false

/-- Authenticated caller identity and global permissions. -/
public structure Principal where
  userId : UserService.UserId
  userName : Option String := none
  permissions : Array String := #[]
  deriving Repr, BEq

/-- Check whether `p` holds a global permission (case-insensitive, trimmed). -/
public def Principal.hasPermission (p : Principal) (perm : String) : Bool :=
  let target := normalize perm
  if target.isEmpty then
    false
  else
    p.permissions.any (fun granted => normalize granted == target)

/-- Check whether `p` holds all global permissions in `perms`. -/
public def Principal.hasAllPermissions (p : Principal) (perms : List String) : Bool :=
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
  hasPermission : Principal → UserService.TenantId → String → IO Bool

/-- Typeclass for checking whether `Principal` holds a permission in a `UserService.TenantId`. -/
public class TenantPermissionChecker (S : Type) where
  hasTenantPermission : S → Principal → UserService.TenantId → String → IO Bool

public instance (priority := low) {S : Type} [State.FromState S TenantChecker] :
    TenantPermissionChecker S where
  hasTenantPermission s principal tenantId perm :=
    (State.FromState.fromState s : TenantChecker).hasPermission principal tenantId perm

private def dedup [BEq α] (xs : List α) : List α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc ++ [x]) []

/-- Check whether `principal` has `perm` globally or in `tenantId`. -/
public def checkTenantPermission {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantId : UserService.TenantId) (perm : String) : IO Bool := do
  if principal.hasPermission perm then
    return true
  TenantPermissionChecker.hasTenantPermission state principal tenantId (normalize perm)

/-- Check whether `principal` has every permission in `perms` globally or across all `tenantIds`.
Global permissions satisfy all tenants without invoking `TenantPermissionChecker`.
If any permission is not global and `tenantIds` is empty, returns `false` (fail-closed). -/
public def checkTenantPermissions {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantIds : List UserService.TenantId) (perms : List String) :
    IO Bool := do
  let missing := perms.filter (fun p => !principal.hasPermission p)
  if missing.isEmpty then
    return true
  let uniqueTenants := dedup tenantIds
  if uniqueTenants.isEmpty then
    return false
  for tid in uniqueTenants do
    for perm in missing do
      let allowed ← TenantPermissionChecker.hasTenantPermission state principal tid (normalize perm)
      if !allowed then
        return false
  return true

end UserService.Permissions
