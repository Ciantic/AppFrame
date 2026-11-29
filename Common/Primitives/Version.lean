namespace Common

structure Version where
  value : Int64 := 0
  deriving Repr, BEq, DecidableEq

end Common
