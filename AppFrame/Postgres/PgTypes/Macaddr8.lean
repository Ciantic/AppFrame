module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `macaddr8`. -/
public structure Macaddr8 where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
