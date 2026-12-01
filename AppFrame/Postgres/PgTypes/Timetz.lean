module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `timetz`. -/
public structure Timetz where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
