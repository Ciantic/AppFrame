namespace Postgres.PgTypes

/-- PostgreSQL `pg_lsn`. -/
structure PgLsn where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
