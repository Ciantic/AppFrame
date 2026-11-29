import Std.Time
import Common.Deriving

namespace Common

structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Primitive

end Common
