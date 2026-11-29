namespace Postgres.PgTypes

/-- PostgreSQL `box`. -/
structure Box where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
