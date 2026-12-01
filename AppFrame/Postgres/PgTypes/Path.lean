module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `path`. -/
public structure Path where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
