module

import Std.Data.HashSet
public import AppFrame.State.Core
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace AppFrame.UserService.Permissions

/-- Authenticated caller identity and global permissions. -/
public structure Principal where
  userId : AppFrame.UserService.UserId
  userName : Option String := none
  permissions : Array AppFrame.UserService.Permission := #[]
  deriving Repr, BEq

/-- Check whether `p` holds a global permission. -/
public def Principal.hasPermission (p : Principal) (perm : AppFrame.UserService.Permission) : Bool :=
  p.permissions.contains perm

/-- Check whether `p` holds all global permissions in `perms`. -/
public def Principal.hasAllPermissions (p : Principal) (perms : List AppFrame.UserService.Permission) : Bool :=
  perms.all p.hasPermission

/-- Deduplicated set of owner tenancies: the `AppFrame.UserService.TenantId` values
that own the rows a payload refers to. -/
public structure OwnerTenantSet where
  private mk ::
  private ids : Std.HashSet AppFrame.UserService.TenantId
  deriving BEq, Inhabited

public def OwnerTenantSet.ofList (ids : List AppFrame.UserService.TenantId) : OwnerTenantSet :=
  ⟨Std.HashSet.ofList ids⟩

public def OwnerTenantSet.singleton (t : AppFrame.UserService.TenantId) : OwnerTenantSet :=
  ⟨({} : Std.HashSet AppFrame.UserService.TenantId).insert t⟩

public def OwnerTenantSet.empty : OwnerTenantSet :=
  ⟨{}⟩

public def OwnerTenantSet.toList (s : OwnerTenantSet) : List AppFrame.UserService.TenantId :=
  s.ids.toList

public def OwnerTenantSet.isEmpty (s : OwnerTenantSet) : Bool :=
  s.ids.isEmpty

public def OwnerTenantSet.contains (s : OwnerTenantSet) (t : AppFrame.UserService.TenantId) : Bool :=
  s.ids.contains t

public def OwnerTenantSet.union (a b : OwnerTenantSet) : OwnerTenantSet :=
  if a.ids.isEmpty then b
  else if b.ids.isEmpty then a
  else ⟨a.ids.union b.ids⟩

public instance : Repr OwnerTenantSet where
  reprPrec s prec := Repr.addAppParen (f!"OwnerTenantSet.ofList {repr s.toList}") prec

public instance : Append OwnerTenantSet :=
  ⟨OwnerTenantSet.union⟩

public instance : EmptyCollection OwnerTenantSet :=
  ⟨OwnerTenantSet.empty⟩

/-- Typeclass extracting the owner tenancies of the rows a value `α` refers to. -/
public class OwnerTenantIds (α : Type) where
  ownerTenantIds : α → OwnerTenantSet

public instance : OwnerTenantIds AppFrame.UserService.TenantId where
  ownerTenantIds t := OwnerTenantSet.singleton t

public instance {α : Type} [OwnerTenantIds α] : OwnerTenantIds (Array α) where
  ownerTenantIds xs :=
    xs.foldl (fun acc x => acc ++ OwnerTenantIds.ownerTenantIds x) OwnerTenantSet.empty

public instance {α : Type} [OwnerTenantIds α] : OwnerTenantIds (List α) where
  ownerTenantIds xs :=
    xs.foldl (fun acc x => acc ++ OwnerTenantIds.ownerTenantIds x) OwnerTenantSet.empty

public instance {α : Type} [OwnerTenantIds α] : OwnerTenantIds (Option α) where
  ownerTenantIds
    | some x => OwnerTenantIds.ownerTenantIds x
    | none => OwnerTenantSet.empty

/-- Concrete tenant-scoped permission checker value for application state `S`. -/
public structure TenantChecker where
  hasPermission : Principal → AppFrame.UserService.TenantId → AppFrame.UserService.Permission → IO Bool

/-- Typeclass for checking whether `Principal` holds a permission in a `AppFrame.UserService.TenantId`. -/
public class TenantPermissionChecker (S : Type) where
  hasTenantPermission : S → Principal → AppFrame.UserService.TenantId → AppFrame.UserService.Permission → IO Bool

public instance (priority := low) {S : Type} [AppFrame.State.FromState S TenantChecker] :
    TenantPermissionChecker S where
  hasTenantPermission s principal tenantId perm :=
    (AppFrame.State.FromState.fromState s : TenantChecker).hasPermission principal tenantId perm

public instance (priority := 5) {E S : Type} [TenantPermissionChecker S] :
    TenantPermissionChecker (AppFrame.State.WithCtx E S) where
  hasTenantPermission w principal tenantId perm :=
    TenantPermissionChecker.hasTenantPermission w.inner principal tenantId perm

/-- Check whether `principal` has `perm` globally or in `tenantId`. -/
public def checkTenantPermission {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantId : AppFrame.UserService.TenantId) (perm : AppFrame.UserService.Permission) : IO Bool := do
  if principal.hasPermission perm then
    return true
  TenantPermissionChecker.hasTenantPermission state principal tenantId perm

/-- Check whether `principal` has every permission in `perms` globally or across all owner tenants.
Global permissions satisfy all tenants without invoking `TenantPermissionChecker`.
If any permission is not global and `ownerTenants` is empty, returns `false` (fail-closed). -/
public def checkTenantPermissions {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (ownerTenants : OwnerTenantSet)
    (perms : List AppFrame.UserService.Permission) :
    IO Bool := do
  let missing := perms.filter (fun p => !principal.hasPermission p)
  if missing.isEmpty then
    return true
  if ownerTenants.isEmpty then
    return false
  for tid in ownerTenants.toList do
    for perm in missing do
      let allowed ← TenantPermissionChecker.hasTenantPermission state principal tid perm
      if !allowed then
        return false
  return true

end AppFrame.UserService.Permissions
