namespace Postgres.PgTypes

/-- PostgreSQL `circle`. -/
structure Circle where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
