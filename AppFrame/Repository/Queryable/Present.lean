module

namespace AppFrame.Repository.Queryable

/-- Three-state value distinguishing an omitted/unselected field (`.absent`)
from an explicitly selected value (`.present v`, where `v` may be `none` for SQL `NULL`). -/
public inductive Present (α : Type) where
  | absent
  | present (v : α)
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Present

public def isPresent : Present α → Bool
  | .present _ => true
  | .absent => false

public def isAbsent : Present α → Bool
  | .absent => true
  | .present _ => false

public def toOption : Present α → Option α
  | .present v => some v
  | .absent => none

public def map (f : α → β) : Present α → Present β
  | .present v => .present (f v)
  | .absent => .absent

end Present

end AppFrame.Repository.Queryable
