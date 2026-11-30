import AppFrame.Common

namespace UserService

structure RoleId where
  value : Common.Uuid
  deriving Common.Primitive

structure Role where
  id : RoleId
  name : String
  deriving Common.Model, Postgres.Table

end UserService
