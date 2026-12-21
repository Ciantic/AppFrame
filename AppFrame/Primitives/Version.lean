module

public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
@[db_default literal 0]
public structure Version where
  value : Int64 := 0
  deriving DbColumn

namespace Version

public instance : AppFrame.Validation.Validatable Version where
  validate v := (fun n => ⟨n⟩) <$> AppFrame.Validation.minInt64 0 "invalid_version" "version must be non-negative" v.value

public instance : AppFrame.Schema.Schema Version where
  schema := AppFrame.Schema.SchemaExpr.min .int 0 |>.branded "Version"

end Version

end AppFrame.Primitives