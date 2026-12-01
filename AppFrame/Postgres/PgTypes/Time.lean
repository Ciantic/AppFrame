module

public import Std.Time

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `time`. -/
public structure Time where
  value : Std.Time.PlainTime
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
