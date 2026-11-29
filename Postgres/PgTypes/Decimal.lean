namespace Postgres.PgTypes

/-- PostgreSQL `decimal` (alias `numeric`). -/
structure Decimal where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
