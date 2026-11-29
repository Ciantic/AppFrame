import Std.Time
import Common.Json

namespace Common

structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
