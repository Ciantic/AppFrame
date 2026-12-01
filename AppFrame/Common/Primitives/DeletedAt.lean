module

public import Std.Time
public import AppFrame.Common.Deriving

namespace AppFrame.Common

public structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Primitive

end AppFrame.Common
