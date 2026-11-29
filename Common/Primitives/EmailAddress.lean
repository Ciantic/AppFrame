import Common.Json

namespace Common

structure EmailAddress where
  value : String
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
