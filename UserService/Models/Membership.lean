import Common
import UserService.Models.User
import UserService.Models.Tenant

namespace UserService

structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List String := []
  deriving Repr, BEq, DecidableEq, Lean.ToJson, Lean.FromJson

def Membership.userRel : Common.Relation Membership User :=
  { name := "user", cardinality := .one }

def Membership.tenantRel : Common.Relation Membership Tenant :=
  { name := "tenant", cardinality := .one }

def User.membershipsRel : Common.Relation User Membership :=
  { name := "memberships", cardinality := .many }

end UserService
