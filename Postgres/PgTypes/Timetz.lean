namespace Postgres.PgTypes

/-- PostgreSQL `timetz`. -/
structure Timetz where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
