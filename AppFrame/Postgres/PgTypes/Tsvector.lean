module

namespace Postgres.PgTypes

/-- PostgreSQL `tsvector`. -/
public structure Tsvector where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
