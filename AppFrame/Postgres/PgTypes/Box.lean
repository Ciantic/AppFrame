module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `box`. -/
public structure Box where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
