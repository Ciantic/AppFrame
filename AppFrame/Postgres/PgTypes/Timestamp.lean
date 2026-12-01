module

public import Std.Time

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `timestamp`. -/
public structure Timestamp where
  value : Std.Time.PlainDateTime
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
