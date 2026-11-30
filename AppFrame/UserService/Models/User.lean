import AppFrame.Common

namespace UserService

structure UserId where
  value : Common.Uuid
  deriving Common.Primitive

structure User where
  id : UserId
  userName : String
  email : Option Common.EmailAddress := none
  displayName : Option String := none
  deriving Common.Model, Postgres.Table

end UserService
