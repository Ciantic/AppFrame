import Std.Time
import Common.Json

namespace Common

structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
