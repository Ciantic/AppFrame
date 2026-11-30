namespace Postgres.PgTypes

/-- PostgreSQL `lseg`. -/
structure Lseg where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
