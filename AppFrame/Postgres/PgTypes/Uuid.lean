module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `uuid`. -/
public structure Uuid where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
