module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `xml`. -/
public structure Xml where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
