module

public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure Uuid where
  value : String
  deriving Primitive

public instance (priority := high) : AppFrame.Postgres.PgType Uuid where
  pgType := .uuid

end AppFrame.Primitives