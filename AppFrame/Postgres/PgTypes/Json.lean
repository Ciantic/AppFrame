module

public import Lean.Data.Json

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `json`. -/
public structure Json where
  value : Lean.Json
  deriving BEq

public instance : Repr Json where
  reprPrec v _ := f!"Json.mk {repr v.value.compress}"

end AppFrame.Postgres.PgTypes
