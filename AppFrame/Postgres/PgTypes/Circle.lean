module

namespace Postgres.PgTypes

/-- PostgreSQL `circle`. -/
public structure Circle where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
