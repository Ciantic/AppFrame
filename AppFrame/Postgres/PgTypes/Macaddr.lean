module

namespace Postgres.PgTypes

/-- PostgreSQL `macaddr`. -/
public structure Macaddr where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
