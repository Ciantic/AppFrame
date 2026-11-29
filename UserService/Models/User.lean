import Common

namespace UserService

structure UserId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure User where
  id : UserId
  userName : String
  email : Option Common.EmailAddress := none
  displayName : Option String := none
  deriving Repr, BEq, DecidableEq

end UserService
