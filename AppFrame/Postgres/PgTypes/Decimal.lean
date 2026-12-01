module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `decimal` (alias `numeric`). -/
public structure Decimal where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
