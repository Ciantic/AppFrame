module

public import AppFrame.Common

namespace AppFrame.UserService

public structure RoleId where
  value : AppFrame.Common.Uuid
  deriving AppFrame.Common.Primitive

public structure Role where
  id : RoleId
  name : String
  deriving AppFrame.Common.Model, AppFrame.Postgres.Table

end AppFrame.UserService
