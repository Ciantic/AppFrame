module

public import AppFrame.Common
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace AppFrame.UserService

public structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List Permission := []
  deriving AppFrame.Common.Model, AppFrame.Postgres.Table

@[expose]
public def Membership.userRel : AppFrame.Common.Relation Membership User :=
  { name := "user", cardinality := .one }

@[expose]
public def Membership.tenantRel : AppFrame.Common.Relation Membership Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def User.membershipsRel : AppFrame.Common.Relation User Membership :=
  { name := "memberships", cardinality := .many }

end AppFrame.UserService
