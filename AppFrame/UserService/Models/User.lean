module

public import AppFrame

namespace AppFrame.UserService

public structure UserId where
  value : AppFrame.Primitives.Uuid
  deriving AppFrame.DbColumn

public structure User where
  id : UserId
  userName : String
  email : Option AppFrame.Primitives.EmailAddress := none
  displayName : Option String := none
  deriving AppFrame.DbTable

end AppFrame.UserService
