namespace Postgres.PgTypes

/-- PostgreSQL `boolean`. -/
structure Boolean where
  value : Bool
  deriving Repr, BEq

end Postgres.PgTypes
