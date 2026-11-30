module

public import Std.Time
public import AppFrame.Common.Deriving

namespace Common

public structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Primitive

end Common
