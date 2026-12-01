module

public import Std.Time
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure CreatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

end AppFrame.Primitives