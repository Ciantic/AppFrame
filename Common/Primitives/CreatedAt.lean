import Std.Time

namespace Common

structure CreatedAt where
  value : Std.Time.Timestamp
  deriving Repr, BEq, DecidableEq

end Common
