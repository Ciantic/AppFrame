module

namespace Postgres.PgTypes

/-- PostgreSQL `box`. -/
public structure Box where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
