module

namespace Postgres.PgTypes

/-- PostgreSQL `boolean`. -/
public structure Boolean where
  value : Bool
  deriving Repr, BEq

end Postgres.PgTypes
