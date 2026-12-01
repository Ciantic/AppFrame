module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `text`. -/
public structure Text where
  value : String
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
