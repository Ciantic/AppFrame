module

public import Lean.Data.Json
public import AppFrame.UserService.Models
public import AppFrame.UserService.Permissions.Core
public import AppFrame.Runner.SQLx

namespace UserService.Permissions

/-- Query `memberships.permissions` for `(userId, tenantId)`. Returns `#[]` when no membership exists. -/
public def getMembershipPermissions (pool : SQLx.Pool) (userId : UserService.UserId)
    (tenantId : UserService.TenantId) : IO (Array String) := do
  let raw ← pool.query
    "SELECT \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = $2"
    #[.uuid userId.value.value, .uuid tenantId.value.value]
  let rows ← match Lean.Json.parse raw with
    | .ok (.arr rs) => pure rs
    | .ok other =>
      throw <| IO.userError s!"UserService.Permissions.getMembershipPermissions: expected JSON array, got {other.compress}"
    | .error err =>
      throw <| IO.userError s!"UserService.Permissions.getMembershipPermissions: invalid JSON: {err}"
  let some row := rows[0]? | return #[]
  match row.getObjValAs? (Array String) "permissions" with
  | .ok perms => return perms
  | .error err =>
    throw <| IO.userError s!"UserService.Permissions.getMembershipPermissions: invalid 'permissions' column: {err}"

/-- Construct a `UserService.Permissions.TenantChecker` backed by `memberships.permissions` in PostgreSQL. -/
public def membershipTenantChecker (pool : SQLx.Pool) : TenantChecker :=
  { hasPermission := fun principal tenantId perm => do
      let perms ← getMembershipPermissions pool principal.userId tenantId
      let target := normalize perm
      if target.isEmpty then
        return false
      return perms.any (fun granted => normalize granted == target) }

end UserService.Permissions
