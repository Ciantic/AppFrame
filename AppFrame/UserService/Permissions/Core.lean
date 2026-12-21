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

/-- One permission check: global, tenant-scoped, user-scoped, or composite tenant+user-scoped. -/
public inductive ScopedPermission where
  | global (perm : AppFrame.UserService.Permission)
  | tenant (tenantId : AppFrame.UserService.TenantId) (perm : AppFrame.UserService.Permission)
  | user (userId : AppFrame.UserService.UserId) (perm : AppFrame.UserService.Permission)
  | tenantUser (tenantId : AppFrame.UserService.TenantId) (userId : AppFrame.UserService.UserId)
      (perm : AppFrame.UserService.Permission)
  deriving Repr, BEq, Hashable

/-- Only explicit grants can satisfy a check without consulting the policy. -/
public def Principal.hasPermission (p : Principal) : ScopedPermission → Bool
  | .global perm | .user _ perm => p.permissions.contains perm
  | .tenant tenantId perm =>
    p.permissions.contains perm ||
    p.tenantPermissions.any (fun (tid, perms) => tid == tenantId && perms.contains perm)
  | .tenantUser tenantId userId perm =>
    p.permissions.contains perm ||
    (p.userId? == some userId &&
      p.tenantPermissions.any (fun (tid, perms) => tid == tenantId && perms.contains perm))

/-- Check whether `p` satisfies all `ScopedPermission` checks in `perms`. -/
public def Principal.hasAllPermissions (p : Principal) (perms : List ScopedPermission) : Bool :=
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

/-- Resolve all outstanding scoped checks for one authorization decision. -/
public structure PermissionChecker where
  checkAll : Principal → Array ScopedPermission → IO Bool

/-- Adapt a policy that evaluates one requirement at a time. -/
public def PermissionChecker.ofSingle (check : Principal → ScopedPermission → IO Bool) :
    PermissionChecker :=
  { checkAll := fun principal checks => checks.allM (check principal) }

/-- A tenant grant also covers the caller's own rows in that tenant.
User-only operations require a separate explicit policy. -/
public def PermissionChecker.ofTenant
    (checkTenant : Principal → TenantId → Permission → IO Bool) : PermissionChecker :=
  ofSingle fun principal sp =>
    match sp with
    | .tenant tid perm => checkTenant principal tid perm
    | .tenantUser tid uid perm =>
      if principal.userId? == some uid then checkTenant principal tid perm else pure false
    | _ => pure false

public class ScopedPermissionChecker (S : Type) where
  databaseKeys : List Lean.Name := []
  checkAll : S → Principal → Array ScopedPermission → IO Bool

public instance (priority := low) {S : Type} [AppFrame.State.FromState S PermissionChecker] :
    ScopedPermissionChecker S where
  checkAll s := (AppFrame.State.FromState.fromState s : PermissionChecker).checkAll

public instance (priority := 5) {E S : Type} [ScopedPermissionChecker S] :
    ScopedPermissionChecker (AppFrame.State.WithCtx E S) where
  databaseKeys := ScopedPermissionChecker.databaseKeys (S := S)
  checkAll w := ScopedPermissionChecker.checkAll w.inner

/-- Global grants are authoritative. Resolve each distinct remaining scoped requirement once. -/
public def checkScopedPermissions {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (checks : Array ScopedPermission) : IO Bool := do
  let mut seen : Std.HashSet ScopedPermission := {}
  let mut pending := #[]
  for sp in checks do
    if seen.contains sp then continue
    seen := seen.insert sp
    if principal.hasPermission sp then continue
    if let .global _ := sp then return false
    pending := pending.push sp
  if pending.isEmpty then return true
  ScopedPermissionChecker.checkAll state principal pending

/-- Without any identified owners only a global grant can authorize the request. -/
public def checkTenantPermissions {S : Type} [ScopedPermissionChecker S]
    (state : S) (principal : Principal) (ownerTenants : OwnerTenantSet)
    (perms : List Permission) : IO Bool :=
  if ownerTenants.isEmpty then
    pure (principal.hasAllPermissions (perms.map ScopedPermission.global))
  else
    let checks := ownerTenants.toList.flatMap fun tid => perms.map (ScopedPermission.tenant tid)
    checkScopedPermissions (state := state) (principal := principal) (checks := checks.toArray)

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

end AppFrame.UserService.Permissions
