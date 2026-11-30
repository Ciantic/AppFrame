namespace Postgres.PgTypes

/-- PostgreSQL `xml`. -/
structure Xml where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
