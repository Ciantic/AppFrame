import Std.Time

namespace Common

structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving Repr, BEq, DecidableEq

end Common
