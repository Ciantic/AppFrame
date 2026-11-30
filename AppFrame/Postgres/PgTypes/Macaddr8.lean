namespace Postgres.PgTypes

/-- PostgreSQL `macaddr8`. -/
structure Macaddr8 where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
