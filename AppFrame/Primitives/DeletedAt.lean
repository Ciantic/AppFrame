module

public import Std.Time
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Primitive

end AppFrame.Primitives