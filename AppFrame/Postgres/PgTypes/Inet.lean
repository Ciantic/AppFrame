module

namespace Postgres.PgTypes

/-- PostgreSQL `inet`. -/
public structure Inet where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
