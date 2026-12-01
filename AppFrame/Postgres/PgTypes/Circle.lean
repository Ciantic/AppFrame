module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `circle`. -/
public structure Circle where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
