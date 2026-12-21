module

import Std.Data.HashMap
import Std.Data.HashSet
public import AppFrame.UserService
public import AppFrame.UserService.Permissions.Core
public import AppFrame.Repository.Queryable.Db
public import AppFrame.Db

namespace AppFrame.UserService.Permissions

open AppFrame.Repository.Queryable

/-- Fetch all required memberships using the shared `Membership` query planner so it works
identically on PostgreSQL and SQLite. Deduplicates tenants and chunks against `min(200, bindBudget - 2)`
so pagination and bind limits cannot silently drop a grant. Keep the result local to this decision
so each check sees the grants visible to the supplied session. -/
public def membershipPermissionChecker {b : Sql.Backend} [Queryable b Membership]
    (db : AppFrame.Db b) : PermissionChecker where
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
    let tenantList := tenants.toArray
    -- Reserve 2 binds for `userId` and `LIMIT`
    let budgetRoom := if db.target.bindBudget > 2 then db.target.bindBudget - 2 else 1
    let chunkSize := min 200 budgetRoom
    let mut grants : Std.HashMap TenantId (Array Permission) := {}
    let mut startIdx := 0
    while startIdx < tenantList.size do
      let endIdx := min (startIdx + chunkSize) tenantList.size
      let chunk := tenantList.extract startIdx endIdx |>.toList
      let q : Query Membership := Membership.query
        |>.filter (Membership.cols.userId.eq userId)
        |>.filter (Membership.cols.tenantId.any chunk)
        |>.limit chunk.length
      let rows ← db.queryModels q (limits := { defaultLimit := chunk.length, maxLimit := max 200 chunk.length })
      for row in rows do
        grants := grants.insert row.tenantId row.permissions.toArray
      startIdx := endIdx
    return checks.all fun sp =>
      match sp with
      | .tenant tid perm | .tenantUser tid _ perm => (grants.getD tid #[]).contains perm
      | _ => false

/-- Resolve memberships on the same connection as the operation inside a batch. -/
@[instance_reducible] public def ScopedPermissionChecker.memberships (S : Type) {b : Sql.Backend}
    [Queryable b Membership]
    [AppFrame.Sql.Table b Tenant]
    [AppFrame.Sql.Table b User]
    [AppFrame.Sql.Table b Role]
    [AppFrame.Sql.Table b Membership]
    [AppFrame.Sql.Table b UserSession]
    [AppFrame.Sql.Table b ApiKey]
    [binding : DatabaseBinding S (UserService.schema b) b] : ScopedPermissionChecker S where
  databaseKeys := [binding.key]
  checkAll state := (membershipPermissionChecker (binding.get state).db).checkAll

end AppFrame.UserService.Permissions
