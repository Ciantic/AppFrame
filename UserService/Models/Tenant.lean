import Common

namespace UserService

structure TenantId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure Tenant where
  id : TenantId
  name : String
  deriving Repr, BEq, DecidableEq

end UserService
