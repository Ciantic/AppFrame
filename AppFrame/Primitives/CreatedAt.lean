module

public import Std.Time
public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure CreatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

public instance : AppFrame.Validation.Validatable CreatedAt where
  validate := pure

end AppFrame.Primitives