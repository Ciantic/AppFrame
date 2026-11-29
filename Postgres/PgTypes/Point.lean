namespace Postgres.PgTypes

/-- PostgreSQL `point`. -/
structure Point where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
