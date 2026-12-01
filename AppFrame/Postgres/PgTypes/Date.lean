module

public import Std.Time

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `date`. -/
public structure Date where
  value : Std.Time.PlainDate
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
