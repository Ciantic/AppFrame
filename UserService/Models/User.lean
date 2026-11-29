import Common

namespace UserService

structure UserId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

structure User where
  id : UserId
  userName : String
  email : Option Common.EmailAddress := none
  displayName : Option String := none
  deriving Repr, BEq, DecidableEq, Lean.ToJson, Lean.FromJson

end UserService
