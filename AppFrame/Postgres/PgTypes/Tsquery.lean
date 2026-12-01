module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `tsquery`. -/
public structure Tsquery where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
