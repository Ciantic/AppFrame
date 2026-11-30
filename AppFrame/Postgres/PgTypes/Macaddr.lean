namespace Postgres.PgTypes

/-- PostgreSQL `macaddr`. -/
structure Macaddr where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
