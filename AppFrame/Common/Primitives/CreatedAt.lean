module

public import Std.Time
public import AppFrame.Common.Deriving

namespace AppFrame.Common

public structure CreatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

end AppFrame.Common
