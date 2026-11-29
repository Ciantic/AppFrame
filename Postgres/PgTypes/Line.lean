namespace Postgres.PgTypes

/-- PostgreSQL `line`. -/
structure Line where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
