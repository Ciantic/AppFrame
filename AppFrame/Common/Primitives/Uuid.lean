import AppFrame.Common.Deriving

namespace Common

structure Uuid where
  value : String
  deriving Primitive

instance (priority := high) : Postgres.PgType Uuid where
  pgType := .uuid

end Common
