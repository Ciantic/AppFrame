import Std.Time
import AppFrame.Common.Deriving

namespace Common

structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

end Common
