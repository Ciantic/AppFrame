module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `float8` (alias `double precision`). -/
public structure Float8 where
  value : Float
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
