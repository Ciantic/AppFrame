import Lean.Data.Json

namespace Postgres.PgTypes

/-- PostgreSQL `json`. -/
structure Json where
  value : Lean.Json
  deriving BEq

instance : Repr Json where
  reprPrec v _ := f!"Json.mk {repr v.value.compress}"

end Postgres.PgTypes
