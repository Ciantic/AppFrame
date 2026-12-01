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
  deriving AppFrame.Model, AppFrame.Postgres.Table

@[expose]
public def Membership.userRel : AppFrame.Relations.Relation Membership User :=
  { name := "user", cardinality := .one }

@[expose]
public def Membership.tenantRel : AppFrame.Relations.Relation Membership Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def User.membershipsRel : AppFrame.Relations.Relation User Membership :=
  { name := "memberships", cardinality := .many }

end AppFrame.UserService
