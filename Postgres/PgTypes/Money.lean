namespace Postgres.PgTypes

/-- PostgreSQL `money`. -/
structure Money where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
