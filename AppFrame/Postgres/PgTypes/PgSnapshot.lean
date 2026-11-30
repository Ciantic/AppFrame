namespace Postgres.PgTypes

/-- PostgreSQL `pg_snapshot`. -/
structure PgSnapshot where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
