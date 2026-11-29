import Std.Time
import Common.Deriving

namespace Common

structure CreatedAt where
  value : Std.Time.Timestamp
  deriving Primitive

end Common
