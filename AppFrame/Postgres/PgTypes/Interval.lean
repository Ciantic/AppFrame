module

namespace Postgres.PgTypes

/-- PostgreSQL `interval`. -/
public structure Interval where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
