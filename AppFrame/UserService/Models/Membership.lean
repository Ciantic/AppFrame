module

public import AppFrame.Common
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.User
public import AppFrame.UserService.Models.Tenant

namespace UserService

public structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List Permission := []
  deriving Common.Model, Postgres.Table

@[expose]
public def Membership.userRel : Common.Relation Membership User :=
  { name := "user", cardinality := .one }

@[expose]
public def Membership.tenantRel : Common.Relation Membership Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def User.membershipsRel : Common.Relation User Membership :=
  { name := "memberships", cardinality := .many }

end UserService
