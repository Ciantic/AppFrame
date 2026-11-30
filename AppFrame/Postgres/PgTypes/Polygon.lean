module

namespace Postgres.PgTypes

/-- PostgreSQL `polygon`. -/
public structure Polygon where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
