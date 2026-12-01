module

public import AppFrame

namespace AppFrame.UserService

public structure RoleId where
  value : AppFrame.Primitives.Uuid
  deriving AppFrame.Primitive

public structure Role where
  id : RoleId
  name : String
  deriving AppFrame.Model, AppFrame.Postgres.Table

end AppFrame.UserService
