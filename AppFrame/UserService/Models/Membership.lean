module

public import AppFrame
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace AppFrame.UserService

@[db_write_guard (tenantId),
  db_query_ops userId (eq, any),
  db_query_ops tenantId (eq, any)]
public structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List Permission := []

@[db_relation, expose]
public def Membership.userRel : AppFrame.Relations.Relation Membership User :=
  { name := "user"
    cardinality := .one
    joinColumns := [("userId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def Membership.tenantRel : AppFrame.Relations.Relation Membership Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def User.membershipsRel : AppFrame.Relations.Relation User Membership :=
  Membership.userRel.inverse (name := "memberships") (cardinality := .many)

deriving instance DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable for Membership

end AppFrame.UserService
