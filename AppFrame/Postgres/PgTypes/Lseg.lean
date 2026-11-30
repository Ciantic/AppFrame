module

namespace Postgres.PgTypes

/-- PostgreSQL `lseg`. -/
public structure Lseg where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
