module

import Std.Data.HashMap
import Std.Data.HashSet
public import AppFrame.UserService.Models
public import AppFrame.UserService.Permissions.Core
public import AppFrame.SQLx

namespace AppFrame.UserService.Permissions

/-- Fetch all required memberships in one statement. Keep the result local to this decision
so subsequent requests and batch entries can observe committed permission changes. -/
public def membershipPermissionChecker (db : AppFrame.SQLx.Db) : PermissionChecker where
  checkAll principal checks := do
    let some userId := principal.userId? | return false
    let mut tenants : Std.HashSet TenantId := {}
    for sp in checks do
      match sp with
      | .tenant tid _ => tenants := tenants.insert tid
      | .tenantUser tid uid _ =>
        if userId != uid then return false
        tenants := tenants.insert tid
      | _ => return false
    if tenants.isEmpty then return true
    let rows ← db.query
      "SELECT \"tenantId\", \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = ANY($2)"
      #[userId, tenants.toArray]
    let mut grants : Std.HashMap TenantId (Array Permission) := {}
    for row in rows do
      let tid ← IO.ofExcept (row.get "tenantId")
      let perms ← IO.ofExcept (row.get "permissions")
      grants := grants.insert tid perms
    return checks.all fun sp =>
      match sp with
      | .tenant tid perm | .tenantUser tid _ perm => (grants.getD tid #[]).contains perm
      | _ => false

end AppFrame.UserService.Permissions
