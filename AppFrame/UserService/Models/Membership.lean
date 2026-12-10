module

public import AppFrame
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace AppFrame.UserService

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

deriving instance AppFrame.DbTable for Membership

end AppFrame.UserService
