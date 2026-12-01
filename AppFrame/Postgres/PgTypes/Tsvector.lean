module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `tsvector`. -/
public structure Tsvector where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
