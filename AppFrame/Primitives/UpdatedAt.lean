module

public import Std.Time
public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

public instance : AppFrame.Validation.Validatable UpdatedAt where
  validate := pure

end AppFrame.Primitives