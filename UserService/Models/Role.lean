import Common

namespace UserService

structure RoleId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure Role where
  id : RoleId
  name : String
  deriving Repr, BEq, DecidableEq

end UserService
