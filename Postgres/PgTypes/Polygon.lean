namespace Postgres.PgTypes

/-- PostgreSQL `polygon`. -/
structure Polygon where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
