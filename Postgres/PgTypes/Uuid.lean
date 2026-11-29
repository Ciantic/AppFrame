namespace Postgres.PgTypes

/-- PostgreSQL `uuid`. -/
structure Uuid where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
