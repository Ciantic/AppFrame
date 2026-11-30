module

namespace Postgres.PgTypes

/-- PostgreSQL `decimal` (alias `numeric`). -/
public structure Decimal where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
