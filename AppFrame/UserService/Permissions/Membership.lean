module

public import Lean.Data.Json
public import AppFrame.UserService.Models
public import AppFrame.UserService.Permissions.Core
public import AppFrame.SQLx

namespace AppFrame.UserService.Permissions

/-- Query `memberships.permissions` for `(userId, tenantId)`. Returns `#[]` when no membership exists. -/
public def getMembershipPermissions (db : AppFrame.SQLx.Db) (userId : AppFrame.UserService.UserId)
    (tenantId : AppFrame.UserService.TenantId) : IO (Array AppFrame.UserService.Permission) := do
  let rows ← db.query
    "SELECT \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = $2"
    #[userId, tenantId]
  let some row := rows[0]? | return #[]
  match row.get "permissions" with
  | .ok perms => return perms
  | .error err =>
    throw <| IO.userError s!"AppFrame.UserService.Permissions.getMembershipPermissions: invalid 'permissions' column: {err}"

/-- Construct a `AppFrame.UserService.Permissions.PermissionChecker` backed by `memberships.permissions` in PostgreSQL.
Checks `memberships` for `.user` subjects on `.tenant` / `.tenantUser`, matches `principal.userId?` on `.user`,
and returns `false` for `.apiKey` subjects unless satisfied by global or pre-resolved `tenantPermissions`. -/
public def membershipPermissionChecker (db : AppFrame.SQLx.Db) : PermissionChecker :=
  PermissionChecker.ofTenant fun principal tenantId perm =>
    match principal.subject with
    | .user userId _ => do
      let perms ← getMembershipPermissions db userId tenantId
      return perms.contains perm
    | .apiKey _ _ => return false

end AppFrame.UserService.Permissions
