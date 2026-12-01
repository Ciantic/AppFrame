module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `line`. -/
public structure Line where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
