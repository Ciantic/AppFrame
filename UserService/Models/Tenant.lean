import Common

namespace UserService

structure TenantId where
  value : Common.Uuid
  deriving Common.Primitive

structure Tenant where
  id : TenantId
  name : String
  deriving Common.Model

end UserService
