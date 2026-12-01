module

public import AppFrame.Common

namespace AppFrame.UserService

public structure UserId where
  value : AppFrame.Common.Uuid
  deriving AppFrame.Common.Primitive

public structure User where
  id : UserId
  userName : String
  email : Option AppFrame.Common.EmailAddress := none
  displayName : Option String := none
  deriving AppFrame.Common.Model, AppFrame.Postgres.Table

end AppFrame.UserService
