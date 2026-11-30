namespace Postgres.PgTypes

/-- PostgreSQL `tsvector`. -/
structure Tsvector where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
