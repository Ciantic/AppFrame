namespace Common

structure EmailAddress where
  value : String
  deriving Repr, BEq, DecidableEq

end Common
