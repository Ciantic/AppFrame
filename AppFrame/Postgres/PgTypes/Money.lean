module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `money`. -/
public structure Money where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
