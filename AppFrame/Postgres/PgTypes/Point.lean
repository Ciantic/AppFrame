module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `point`. -/
public structure Point where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
