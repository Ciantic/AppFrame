module

namespace AppFrame.Repository.Queryable

/-- Three-state value distinguishing an omitted/unselected field (`.absent`)
from an explicitly selected value (`.present v`, where `v` may be `none` for SQL `NULL`).

This is an implementation detail of `deriving DbQueryable`: it types the fields of the
generated `M.Projection`. Prefer `queryInto` (see `@[projection_of]`) when you want plain
Lean DTOs instead of inspecting `Present` values. -/
public inductive Present (α : Type) where
  | absent
  | present (v : α)
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Present

public def isAbsent : Present α → Bool
  | .absent => true
  | .present _ => false

end Present

end AppFrame.Repository.Queryable
