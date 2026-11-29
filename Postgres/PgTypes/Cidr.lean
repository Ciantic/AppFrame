namespace Postgres.PgTypes

/-- PostgreSQL `cidr`. -/
structure Cidr where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
