module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `pg_lsn`. -/
public structure PgLsn where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
