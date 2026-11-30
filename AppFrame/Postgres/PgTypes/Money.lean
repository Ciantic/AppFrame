module

namespace Postgres.PgTypes

/-- PostgreSQL `money`. -/
public structure Money where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
