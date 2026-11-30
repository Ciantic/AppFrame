module

namespace Postgres.PgTypes

/-- PostgreSQL `xml`. -/
public structure Xml where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
