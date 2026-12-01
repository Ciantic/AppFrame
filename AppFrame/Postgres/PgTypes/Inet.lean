module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `inet`. -/
public structure Inet where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
