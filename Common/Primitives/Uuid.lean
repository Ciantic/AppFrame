import Common.Json

namespace Common

structure Uuid where
  value : String
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
