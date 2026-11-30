module

namespace Postgres.PgTypes

/-- PostgreSQL `uuid`. -/
public structure Uuid where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
