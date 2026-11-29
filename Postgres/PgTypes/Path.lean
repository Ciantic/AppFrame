namespace Postgres.PgTypes

/-- PostgreSQL `path`. -/
structure Path where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
