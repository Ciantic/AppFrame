module

namespace Postgres.PgTypes

/-- PostgreSQL `line`. -/
public structure Line where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
