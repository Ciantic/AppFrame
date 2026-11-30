module

namespace Postgres.PgTypes

/-- PostgreSQL `cidr`. -/
public structure Cidr where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
