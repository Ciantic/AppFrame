namespace Postgres.PgTypes

/-- PostgreSQL `text`. -/
structure Text where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
