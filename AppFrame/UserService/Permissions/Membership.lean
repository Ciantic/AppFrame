module

public import Lean.Data.Json
public import AppFrame.UserService.Models
public import AppFrame.UserService.Permissions.Core
public import AppFrame.Runner.SQLx

namespace AppFrame.UserService.Permissions

/-- Query `memberships.permissions` for `(userId, tenantId)`. Returns `#[]` when no membership exists. -/
public def getMembershipPermissions (pool : AppFrame.Runner.SQLx.Pool) (userId : AppFrame.UserService.UserId)
    (tenantId : AppFrame.UserService.TenantId) : IO (Array AppFrame.UserService.Permission) := do
  let raw ← pool.query
    "SELECT \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = $2"
    #[.uuid userId.value.value, .uuid tenantId.value.value]
  let rows ← match Lean.Json.parse raw with
    | .ok (.arr rs) => pure rs
    | .ok other =>
      throw <| IO.userError s!"AppFrame.UserService.Permissions.getMembershipPermissions: expected JSON array, got {other.compress}"
    | .error err =>
      throw <| IO.userError s!"AppFrame.UserService.Permissions.getMembershipPermissions: invalid JSON: {err}"
  let some row := rows[0]? | return #[]
  match row.getObjValAs? (Array AppFrame.UserService.Permission) "permissions" with
  | .ok perms => return perms
  | .error err =>
    throw <| IO.userError s!"AppFrame.UserService.Permissions.getMembershipPermissions: invalid 'permissions' column: {err}"

/-- Construct a `AppFrame.UserService.Permissions.TenantChecker` backed by `memberships.permissions` in PostgreSQL. -/
public def membershipTenantChecker (pool : AppFrame.Runner.SQLx.Pool) : TenantChecker :=
  { hasPermission := fun principal tenantId perm => do
      let perms ← getMembershipPermissions pool principal.userId tenantId
      return perms.contains perm }

end AppFrame.UserService.Permissions
