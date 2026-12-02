module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure Version where
  value : Int64 := 0
  deriving Primitive

namespace Version

public instance : AppFrame.Zod.HasZodSpec Version where
  spec := AppFrame.Zod.ZodSpec.int64
    |>.minInt64 0 "invalid_version" "version must be non-negative"
    |>.brand "Version"
    |>.wrap (·.value) (fun v => ⟨v⟩)

end Version

end AppFrame.Primitives