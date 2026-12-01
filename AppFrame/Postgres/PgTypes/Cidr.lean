module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `cidr`. -/
public structure Cidr where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
