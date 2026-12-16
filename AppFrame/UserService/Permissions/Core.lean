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

/-- One permission check: global, tenant-scoped, user-scoped, or composite tenant+user-scoped. -/
public inductive ScopedPermission where
  | global (perm : AppFrame.UserService.Permission)
  | tenant (tenantId : AppFrame.UserService.TenantId) (perm : AppFrame.UserService.Permission)
  | user (userId : AppFrame.UserService.UserId) (perm : AppFrame.UserService.Permission)
  | tenantUser (tenantId : AppFrame.UserService.TenantId) (userId : AppFrame.UserService.UserId)
      (perm : AppFrame.UserService.Permission)
  deriving Repr, BEq

/-- Concrete scoped permission checker value for application state `S`. -/
public structure PermissionChecker where
  hasPermission : Principal → ScopedPermission → IO Bool

/-- Build a `PermissionChecker` from a tenant-level check `Principal → TenantId → Permission → IO Bool`,
granting `.user` when `principal.userId? == some uid` and `.tenantUser` when both user and tenant match. -/
public def PermissionChecker.ofTenant
    (checkTenant : Principal → AppFrame.UserService.TenantId → AppFrame.UserService.Permission → IO Bool) :
    PermissionChecker :=
  { hasPermission := fun principal sp =>
      match sp with
      | .global perm => pure (principal.hasPermission perm)
      | .tenant tid perm =>
        if principal.hasPermission perm || principal.hasTenantPermission tid perm then
          pure true
        else
          checkTenant principal tid perm
      | .user uid perm =>
        pure (principal.hasPermission perm || principal.userId? == some uid)
      | .tenantUser tid uid perm => do
        if principal.hasPermission perm then
          return true
        if principal.userId? != some uid then
          return false
        if principal.hasTenantPermission tid perm then
          return true
        checkTenant principal tid perm }

/-- Typeclass for checking `ScopedPermission` against application state `S`. -/
public class ScopedPermissionChecker (S : Type) where
  hasScopedPermission : S → Principal → ScopedPermission → IO Bool

public instance (priority := low) {S : Type} [AppFrame.State.FromState S PermissionChecker] :
    ScopedPermissionChecker S where
  hasScopedPermission s principal sp :=
    (AppFrame.State.FromState.fromState s : PermissionChecker).hasPermission principal sp

public instance (priority := 5) {E S : Type} [ScopedPermissionChecker S] :
    ScopedPermissionChecker (AppFrame.State.WithCtx E S) where
  hasScopedPermission w principal sp :=
    ScopedPermissionChecker.hasScopedPermission w.inner principal sp

/-- Check whether `principal` satisfies a single `ScopedPermission`, short-circuiting on global
`principal.permissions` (and pre-resolved `principal.tenantPermissions` for `.tenant`) before
consulting `ScopedPermissionChecker`. -/
public def checkScopedPermission {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (sp : ScopedPermission) : IO Bool :=
  match sp with
  | .global perm =>
    if principal.hasPermission perm then
      pure true
    else
      ScopedPermissionChecker.hasScopedPermission state principal sp
  | .tenant tid perm =>
    if principal.hasPermission perm || principal.hasTenantPermission tid perm then
      pure true
    else
      ScopedPermissionChecker.hasScopedPermission state principal sp
  | .user _ perm =>
    if principal.hasPermission perm then
      pure true
    else
      ScopedPermissionChecker.hasScopedPermission state principal sp
  | .tenantUser _ _ perm =>
    if principal.hasPermission perm then
      pure true
    else
      ScopedPermissionChecker.hasScopedPermission state principal sp

/-- Check whether `principal` satisfies every `ScopedPermission` in `checks`. -/
public def checkScopedPermissions {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (checks : List ScopedPermission) : IO Bool := do
  for sp in checks do
    let allowed ← checkScopedPermission state principal sp
    if !allowed then
      return false
  return true

/-- Check whether `principal` has `perm` globally, in `principal.tenantPermissions`, or in `tenantId` via `ScopedPermissionChecker`. -/
public def checkTenantPermission {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (tenantId : AppFrame.UserService.TenantId) (perm : AppFrame.UserService.Permission) : IO Bool :=
  checkScopedPermission state principal (.tenant tenantId perm)

/-- Check whether `principal` has every permission in `perms` globally, in `principal.tenantPermissions`, or across all owner tenants.
Global and pre-resolved tenant permissions satisfy checks without invoking `ScopedPermissionChecker`.
If any permission is not global and `ownerTenants` is empty, returns `false` (fail-closed). -/
public def checkTenantPermissions {S : Type} [ScopedPermissionChecker S]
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
        let allowed ← ScopedPermissionChecker.hasScopedPermission state principal (.tenant tid perm)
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

/-- Check whether `principal` holds every permission in `perms` for all `userIds` via
`ScopedPermissionChecker`. If any permission is not global and `userIds` is empty, returns `false`. -/
public def checkUserPermissions {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (userIds : Array AppFrame.UserService.UserId)
    (perms : List AppFrame.UserService.Permission) : IO Bool := do
  let missing := perms.filter (fun p => !principal.hasPermission p)
  if missing.isEmpty then
    return true
  if userIds.isEmpty then
    return false
  for uid in userIds do
    for perm in missing do
      let allowed ← ScopedPermissionChecker.hasScopedPermission state principal (.user uid perm)
      if !allowed then
        return false
  return true

/-- Check whether `principal` holds every permission in `perms` for all `(tenantId, userId)` pairs
via `ScopedPermissionChecker`. If any permission is not global and either `ownerTenants` or
`userIds` is empty, returns `false`. -/
public def checkTenantUserPermissions {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (ownerTenants : OwnerTenantSet)
    (userIds : Array AppFrame.UserService.UserId)
    (perms : List AppFrame.UserService.Permission) : IO Bool := do
  let missing := perms.filter (fun p => !principal.hasPermission p)
  if missing.isEmpty then
    return true
  if ownerTenants.isEmpty || userIds.isEmpty then
    return false
  for tid in ownerTenants.toList do
    for uid in userIds do
      for perm in missing do
        let allowed ← ScopedPermissionChecker.hasScopedPermission state principal (.tenantUser tid uid perm)
        if !allowed then
          return false
  return true

end AppFrame.UserService.Permissions
