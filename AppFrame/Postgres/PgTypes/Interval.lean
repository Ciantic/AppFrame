module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `interval`. -/
public structure Interval where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
