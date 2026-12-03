module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure Version where
  value : Int64 := 0
  deriving Primitive

namespace Version

public instance : AppFrame.Validation.Validatable Version where
  validate v := (fun n => ⟨n⟩) <$> AppFrame.Validation.minInt64 0 "invalid_version" "version must be non-negative" v.value

public instance : AppFrame.Zod.ZodSchema Version where
  schema := AppFrame.Zod.ZodExpr.min .int 0 |>.branded "Version"

end Version

end AppFrame.Primitives