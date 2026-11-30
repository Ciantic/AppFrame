module

public import AppFrame.Common

namespace UserService

public structure RoleId where
  value : Common.Uuid
  deriving Common.Primitive

public structure Role where
  id : RoleId
  name : String
  deriving Common.Model, Postgres.Table

end UserService
