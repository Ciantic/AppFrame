module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `boolean`. -/
public structure Boolean where
  value : Bool
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
