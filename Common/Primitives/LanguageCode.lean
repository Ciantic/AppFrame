import Common.Json

namespace Common

structure LanguageCode where
  value : String
  deriving Repr, BEq, DecidableEq, ToJsonTransparent, FromJsonTransparent

end Common
