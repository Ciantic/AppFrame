module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `polygon`. -/
public structure Polygon where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
