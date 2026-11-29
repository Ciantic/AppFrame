import Common.Json

namespace Common

structure Version where
  value : Int64 := 0
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
