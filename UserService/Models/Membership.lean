import UserService.Models.User
import UserService.Models.Tenant

namespace UserService

structure Membership where
  userId : UserId
  tenantId : TenantId
  permissions : List String := []
  deriving Repr, BEq, DecidableEq

end UserService
