namespace Common

structure Uuid where
  value : String
  deriving Repr, BEq, DecidableEq

end Common
