module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `macaddr`. -/
public structure Macaddr where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
