module

public import Std.Time

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `timestamptz`. -/
public structure Timestamptz where
  value : Std.Time.Timestamp
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
