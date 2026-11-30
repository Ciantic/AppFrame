namespace Postgres.PgTypes

/-- PostgreSQL `interval`. -/
structure Interval where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
