module

public import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `timestamptz`. -/
public structure Timestamptz where
  value : Std.Time.Timestamp
  deriving Repr, BEq

end Postgres.PgTypes
