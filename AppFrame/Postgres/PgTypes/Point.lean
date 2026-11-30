module

namespace Postgres.PgTypes

/-- PostgreSQL `point`. -/
public structure Point where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
