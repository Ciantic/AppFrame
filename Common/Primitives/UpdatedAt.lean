import Std.Time

namespace Common

structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving Repr, BEq, DecidableEq

end Common
