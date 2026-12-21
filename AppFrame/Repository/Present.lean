module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Schema.Core
public import AppFrame.Validation

namespace AppFrame.Repository

/-- Presence wrapper distinguishing an omitted/absent field (`.absent`) from an explicitly
supplied value (`.present v`).

Shared across repository contracts:
- **`M.Projection` (`DbQueryable`)**: `.absent` means unselected; `.present none` means SQL `NULL`.
- **`M.Insert` (`DbInsertable`)**: `.absent` emits SQL `DEFAULT`; `.present v` binds `$N` (so for
  nullable `Option T` / `DeletedAt` columns, `.present none` / `.present {}` binds SQL `NULL`).
- **Future `M.Patch`**: `.absent` leaves the column unchanged; `.present v` updates it. -/
public inductive Present (α : Type) where
  | absent
  | present (v : α)
  deriving Repr, BEq, DecidableEq, Hashable, Inhabited

namespace Present

public def isAbsent {α : Type} : Present α → Bool
  | .absent => true
  | .present _ => false

public def toOption {α : Type} : Present α → Option α
  | .absent => none
  | .present v => some v

public def ofOption {α : Type} : Option α → Present α
  | none => .absent
  | some v => .present v

/-- Convert to an optional SQL bind cell for backend `b`:
- `.absent` → `.ok none` (emit SQL `DEFAULT`)
- `.present v` → `some <$> SqlColumn.encode (b := b) v` (binds `$N`, which is SQL `NULL` for `none` / `{}`) -/
public def toSqlCell (b : AppFrame.Sql.Backend) {α : Type} [AppFrame.Sql.SqlColumn b α] :
    Present α → Except String (Option AppFrame.Sql.SqlValue)
  | .absent => .ok none
  | .present v => some <$> AppFrame.Sql.SqlColumn.encode (b := b) v

/-- Encode as zero or one JSON object entry:
- `.absent` produces `[]` (key absent)
- `.present v` produces `[(key, Lean.toJson v)]` (which is `null` for `none` / `{}`) -/
public def toJsonEntry {α : Type} [Lean.ToJson α]
    (key : String) : Present α → List (String × Lean.Json)
  | .absent => []
  | .present v => [(key, Lean.toJson v)]

/-- Decode from a JSON object, preserving absence vs presence (including explicit `null` when
`α` accepts `null`, such as `Option T` or `DeletedAt`):
- missing key → `.absent`
- any present JSON value `v` → `.present <$> Lean.fromJson? v` -/
public def decodeField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) : Except String (Present α) :=
  match j.getObjVal? key with
  | .error _ => .ok .absent
  | .ok v => .present <$> Lean.fromJson? v

/-- Decode a DB-defaulted non-nullable field (`id`, `createdAt`, `updatedAt`) from JSON:
omitted or `null` yields `.absent` (SQL `DEFAULT`); any other value decodes via `FromJson`. -/
public def decodeDefaultableField {α : Type} [Lean.FromJson α]
    (j : Lean.Json) (key : String) : Except String (Present α) :=
  match j.getObjVal? key with
  | .error _ => .ok .absent
  | .ok .null => .ok .absent
  | .ok v => .present <$> Lean.fromJson? v

end Present

public instance {α : Type} : Coe α (Present α) where
  coe := .present

public instance {α : Type} [AppFrame.Validation.Validatable α] :
    AppFrame.Validation.Validatable (Present α) where
  validate
    | .absent => .ok .absent
    | .present v => .present <$> AppFrame.Validation.Validatable.validate v

public instance {α : Type} [AppFrame.Schema.Schema α] :
    AppFrame.Schema.Schema (Present α) where
  schema :=
    match AppFrame.Schema.Schema.schema α with
    | .exactOptional inner => .exactOptional inner
    | other => .exactOptional other

end AppFrame.Repository
