module

namespace Postgres.PgTypes

/-- PostgreSQL `pg_snapshot`. -/
public structure PgSnapshot where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
