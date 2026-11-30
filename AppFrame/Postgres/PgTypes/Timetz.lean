module

namespace Postgres.PgTypes

/-- PostgreSQL `timetz`. -/
public structure Timetz where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
