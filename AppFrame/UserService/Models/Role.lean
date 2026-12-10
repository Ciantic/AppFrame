module

public import AppFrame

namespace AppFrame.UserService

public structure RoleId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

public structure Role where
  id : RoleId
  name : String
  deriving AppFrame.DbTable

end AppFrame.UserService
