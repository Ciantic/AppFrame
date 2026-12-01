module

public import AppFrame.Common.Deriving

namespace AppFrame.Common

public structure Uuid where
  value : String
  deriving Primitive

public instance (priority := high) : AppFrame.Postgres.PgType Uuid where
  pgType := .uuid

end AppFrame.Common
