namespace Postgres.PgTypes

/-- PostgreSQL `inet`. -/
structure Inet where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
