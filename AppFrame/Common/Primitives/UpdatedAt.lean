module

public import Std.Time
public import AppFrame.Common.Deriving

namespace Common

public structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

end Common
