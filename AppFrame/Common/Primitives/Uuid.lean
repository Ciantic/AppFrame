module

public import AppFrame.Common.Deriving

namespace Common

public structure Uuid where
  value : String
  deriving Primitive

public instance (priority := high) : Postgres.PgType Uuid where
  pgType := .uuid

end Common
