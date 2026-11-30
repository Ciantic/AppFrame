module

public import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `time`. -/
public structure Time where
  value : Std.Time.PlainTime
  deriving Repr, BEq

end Postgres.PgTypes
