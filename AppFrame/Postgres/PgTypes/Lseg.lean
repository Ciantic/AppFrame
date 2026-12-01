module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `lseg`. -/
public structure Lseg where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
