namespace Postgres.PgTypes

/-- PostgreSQL `tsquery`. -/
structure Tsquery where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
