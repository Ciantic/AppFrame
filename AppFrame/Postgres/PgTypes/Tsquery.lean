module

namespace Postgres.PgTypes

/-- PostgreSQL `tsquery`. -/
public structure Tsquery where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
