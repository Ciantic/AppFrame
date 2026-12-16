module

import Std.Data.HashSet
public import AppFrame.State.Core
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.ApiKey
public import AppFrame.UserService.Models.Tenant

namespace AppFrame.UserService.Permissions

/-- Authenticated caller identity. -/
public inductive Subject where
  | user (id : AppFrame.UserService.UserId) (userName : Option String := none)
  | apiKey (id : AppFrame.UserService.ApiKeyId) (name : Option String := none)
  deriving Repr, BEq

/-- String representation of a `Subject` identifier. -/
public def Subject.id : Subject → String
  | .user id _ => id.value.value
  | .apiKey id _ => id.value.value

/-- Optional human-readable name associated with a `Subject`. -/
public def Subject.displayName? : Subject → Option String
  | .user _ userName => userName
  | .apiKey _ name => name

/-- Authenticated caller identity, global permissions, and optional pre-resolved tenant permissions. -/
public structure Principal where
  subject : Subject
  permissions : Array AppFrame.UserService.Permission := #[]
  tenantPermissions : Array (AppFrame.UserService.TenantId × Array AppFrame.UserService.Permission) := #[]
  deriving Repr, BEq

/-- Extract the `UserId` when `p.subject` is `.user`. -/
public def Principal.userId? (p : Principal) : Option AppFrame.UserService.UserId :=
  match p.subject with
  | .user id _ => some id
  | .apiKey _ _ => none

/-- Extract the `ApiKeyId` when `p.subject` is `.apiKey`. -/
public def Principal.apiKeyId? (p : Principal) : Option AppFrame.UserService.ApiKeyId :=
  match p.subject with
  | .apiKey id _ => some id
  | .user _ _ => none

/-- String identifier for `p.subject`. -/
public def Principal.subjectId (p : Principal) : String :=
  p.subject.id

/-- Optional human-readable name for `p.subject`. -/
public def Principal.displayName? (p : Principal) : Option String :=
  p.subject.displayName?

/-- Check whether `p` holds a global permission. -/
public def Principal.hasPermission (p : Principal) (perm : AppFrame.UserService.Permission) : Bool :=
  p.permissions.contains perm

/-- Check whether `p` holds all global permissions in `perms`. -/
public def Principal.hasAllPermissions (p : Principal) (perms : List AppFrame.UserService.Permission) : Bool :=
  perms.all p.hasPermission

/-- Check whether `p` holds `perm` in `tenantId` via pre-resolved `tenantPermissions`. -/
public def Principal.hasTenantPermission (p : Principal) (tenantId : AppFrame.UserService.TenantId)
    (perm : AppFrame.UserService.Permission) : Bool :=
  p.tenantPermissions.any (fun (tid, perms) => tid == tenantId && perms.contains perm)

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

/-- Check whether `principal` has `perm` globally, in `principal.tenantPermissions`, or in `tenantId` via `TenantPermissionChecker`. -/
public def checkTenantPermission {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (tenantId : AppFrame.UserService.TenantId) (perm : AppFrame.UserService.Permission) : IO Bool := do
  if principal.hasPermission perm || principal.hasTenantPermission tenantId perm then
    return true
  TenantPermissionChecker.hasTenantPermission state principal tenantId perm

/-- Check whether `principal` has every permission in `perms` globally, in `principal.tenantPermissions`, or across all owner tenants.
Global and pre-resolved tenant permissions satisfy checks without invoking `TenantPermissionChecker`.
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
      if !principal.hasTenantPermission tid perm then
        let allowed ← TenantPermissionChecker.hasTenantPermission state principal tid perm
        if !allowed then
          return false
  return true

/-- Write-guard scope recognized by `AppFrame.UserService.Permissions`. -/
public inductive GuardScope where
  | global
  | tenant
  | user
  | tenantUser
  deriving Repr, BEq, DecidableEq

/-- Whether `scope` is scoped (non-global). -/
public def GuardScope.isScoped : GuardScope → Bool
  | .global => false
  | _ => true

/-- Compile-time mapping from a model's `WriteGuards` column list to a `UserService` `GuardScope`.
Unsupported write-guard combinations intentionally have no instance so misconfigured models
fail at compile time. -/
public class GuardScopeOf (guards : List String) (scope : outParam GuardScope) where

public instance : GuardScopeOf [] .global where
public instance : GuardScopeOf ["tenantId"] .tenant where
public instance : GuardScopeOf ["userId"] .user where
public instance : GuardScopeOf ["tenantId", "userId"] .tenantUser where
public instance : GuardScopeOf ["userId", "tenantId"] .tenantUser where

/-- Check whether `principal` has `perm` globally or matches `userId`. -/
public def checkUserPermission (principal : Principal) (userId : AppFrame.UserService.UserId)
    (perm : AppFrame.UserService.Permission) : Bool :=
  principal.hasPermission perm || principal.userId? == some userId

/-- Check whether `principal` has all `perms` globally, or matches every `userId` in `userIds`.
If any permission is not global and `userIds` is empty, returns `false` (fail-closed). -/
public def checkUserPermissions (principal : Principal) (userIds : Array AppFrame.UserService.UserId)
    (perms : List AppFrame.UserService.Permission) : Bool :=
  if principal.hasAllPermissions perms then
    true
  else
    !userIds.isEmpty && userIds.all (fun uid => principal.userId? == some uid)

/-- Check whether `principal` has all `perms` globally, or both matches every `userId` in `userIds`
and holds every missing permission in every tenant of `ownerTenants`.
If any permission is not global and either `ownerTenants` or `userIds` is empty, returns `false`. -/
public def checkTenantUserPermissions {S : Type} [TenantPermissionChecker S]
    (state : S) (principal : Principal) (ownerTenants : OwnerTenantSet)
    (userIds : Array AppFrame.UserService.UserId)
    (perms : List AppFrame.UserService.Permission) : IO Bool := do
  if principal.hasAllPermissions perms then
    return true
  if ownerTenants.isEmpty || userIds.isEmpty then
    return false
  if !userIds.all (fun uid => principal.userId? == some uid) then
    return false
  checkTenantPermissions state principal ownerTenants perms

end AppFrame.UserService.Permissions
