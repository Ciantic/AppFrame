import Common

namespace UserService

structure RoleId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

structure Role where
  id : RoleId
  name : String
  deriving Repr, BEq, DecidableEq, Lean.ToJson, Lean.FromJson

end UserService
