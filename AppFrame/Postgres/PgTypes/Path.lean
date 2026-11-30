module

namespace Postgres.PgTypes

/-- PostgreSQL `path`. -/
public structure Path where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
