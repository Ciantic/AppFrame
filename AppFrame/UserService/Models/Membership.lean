import AppFrame.Common
import AppFrame.UserService.Models.User
import AppFrame.UserService.Models.Tenant

namespace UserService

structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List String := []
  deriving Common.Model, Postgres.Table

def Membership.userRel : Common.Relation Membership User :=
  { name := "user", cardinality := .one }

def Membership.tenantRel : Common.Relation Membership Tenant :=
  { name := "tenant", cardinality := .one }

def User.membershipsRel : Common.Relation User Membership :=
  { name := "memberships", cardinality := .many }

end UserService
