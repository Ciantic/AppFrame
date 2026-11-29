import Common

namespace UserService

structure TenantId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

structure Tenant where
  id : TenantId
  name : String
  deriving Repr, BEq, DecidableEq, Lean.ToJson, Lean.FromJson

end UserService
