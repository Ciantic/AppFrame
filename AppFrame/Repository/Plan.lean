module

public import AppFrame.Sql

namespace AppFrame.Repository

open AppFrame.Sql

/-- Expected result column metadata carried by a compiled statement. -/
public structure ResultColumn where
  alias : String
  sqlType : SqlTypeKind
  nullable : Bool := false
  deriving Repr, BEq

/-- A slot for an application-generated default value filled at execution time. -/
public structure GenSlot where
  /-- Zero-based input row index. -/
  rowIndex : Nat
  /-- Zero-based column ordinal in `TableSchema.columns`. -/
  colIndex : Nat
  /-- Model name for error reporting. -/
  modelName : String
  /-- Field / column name for error reporting. -/
  fieldName : String
  /-- Logical column type for post-generation validation. -/
  sqlType : SqlTypeKind
  /-- Whether the value comes from the transaction clock, UUIDv7, or a user `app` action. -/
  source : DefaultValue
  deriving Repr, BEq

/-- A bind parameter in a compiled statement: either a static constant, a reference to a
generated slot, or a backend-specific binder combining constants and resolved slots
(for example PostgreSQL array packing). -/
public inductive Bind where
  | const (value : SqlValue)
  | slot (slotIndex : Nat) (label : String := "")
  | computed (description : String) (resolve : Array SqlValue → Except String SqlValue)

namespace Bind

/-- Format a bind parameter for offline plan inspection. -/
public def format : Bind → String
  | .const v => reprStr v
  | .slot idx label =>
    if label.isEmpty then s!"<slot #{idx}>" else s!"<slot #{idx}: {label}>"
  | .computed desc _ => s!"<computed: {desc}>"

/-- Resolve a bind parameter given the filled `slotValues` array. -/
public def resolve (slotValues : Array SqlValue) : Bind → Except String SqlValue
  | .const v => .ok v
  | .slot idx label =>
    match slotValues[idx]? with
    | some v => .ok v
    | none => .error s!"missing generated value for slot #{idx} ({label})"
  | .computed _ f => f slotValues

/-- Extract the constant `SqlValue` when the bind has no unresolved slots. -/
public def asConst? : Bind → Option SqlValue
  | .const v => some v
  | _ => none

end Bind

/-- A compiled, executable SQL statement with ordered binds and expected result columns. -/
public structure Statement where
  sql : String
  binds : Array Bind := #[]
  resultColumns : Array ResultColumn := #[]

namespace Statement

/-- Resolve all binds using `slotValues`. -/
public def resolveBinds (stmt : Statement) (slotValues : Array SqlValue := #[]) :
    Except String (Array SqlValue) :=
  stmt.binds.mapM (Bind.resolve slotValues)

/-- Extract constant bind parameters (only valid for statements with no unresolved slots). -/
public def constParams (stmt : Statement) : Array SqlValue :=
  stmt.binds.filterMap Bind.asConst?

/-- Format the statement SQL and binds for offline inspection. -/
public def format (stmt : Statement) : String :=
  let bindStrs := stmt.binds.map Bind.format |>.toList
  s!"SQL:\n  {stmt.sql}\nParams ({stmt.binds.size}): {bindStrs}"

end Statement

/-- A compiled child-query template for split-query `include`s or nested DTO projections. -/
public structure ChildTemplate where
  /-- Relation path from the root model (e.g. `["rows"]` or `["customer", "addresses"]`). -/
  path : List String
  /-- Target database table name. -/
  tableName : String
  /-- Rendered SQL template for offline inspection. -/
  sqlTemplate : String
  /-- Preview parameters (`none` for unbound parent join keys, `some v` for static filters). -/
  previewParams : Array (Option SqlValue) := #[]
  /-- Instantiate 0 or more executable statements once distinct parent key tuples are known. -/
  instantiate : Array (Array SqlValue) → Except PlanError (Array Statement)

/-- Optional synthetic column tag attached to each row returned by a write step
(used e.g. to attach SQLite's merge action `"INSERT"` / `"UPDATE"`). -/
public structure RowTag where
  column : String
  value : SqlValue
  deriving Repr, BEq

/-- A single step inside a compiled write plan. -/
public inductive WriteStep where
  /-- Execute a statement and collect its returned rows. -/
  | statement
      (stmt : Statement)
      (rowIndex? : Option Nat := none)
      (tag? : Option RowTag := none)
  /-- Execute `first`; if it returns no rows, execute `fallback`. -/
  | conditional
      (first : Statement)
      (firstTag? : Option RowTag := none)
      (fallback : Statement)
      (fallbackTag? : Option RowTag := none)
      (rowIndex? : Option Nat := none)

namespace WriteStep

/-- All statements referenced by this step (in order). -/
public def statements : WriteStep → List Statement
  | .statement s _ _ => [s]
  | .conditional first _ fallback _ _ => [first, fallback]

/-- Format this write step for offline plan inspection. -/
public def format : WriteStep → String
  | .statement s _ _ => s.format
  | .conditional first _ fallback _ _ =>
    s!"IF EMPTY:\n  {first.format}\nTHEN:\n  {fallback.format}"

end WriteStep

/-- Pure factory producing scoped diagnostic lookup statements for missed input ordinals. -/
public abbrev DiagnosticFactory := Array Nat → Except PlanError (Array Statement)

/-- Generic compiled write plan shared across insert, patch, delete, and merge. -/
public structure WritePlan (α : Type) where
  target : Target
  slots : Array GenSlot := #[]
  defaultResolver : DefaultResolver := emptyDefaultResolver
  steps : Array WriteStep := #[]
  expectedCount : Nat := 0
  /-- Expected logical key strings aligned with input ordinals `0 .. expectedCount - 1`
  (used for set-based miss detection and input-order reconstruction). -/
  expectedKeys : Array String := #[]
  /-- Extract logical key string from a returned row (for set-based miss detection). -/
  extractRowKey? : Option (SqlRow → Except String String) := none
  /-- Whether missed rows can be version conflicts (triggers diagnostic lookup). -/
  hasVersionCheck : Bool := false
  diagnostics? : Option DiagnosticFactory := none
  /-- Decode collected rows (paired with optional input ordinal) into the final result array. -/
  decodeResult : Array (Option Nat × SqlRow) → Except String (Array α)

namespace WritePlan

/-- All statements across all steps of the write plan. -/
public def statements {α : Type} (plan : WritePlan α) : List Statement :=
  plan.steps.toList.flatMap WriteStep.statements

/-- Format the write plan including target, slots, and all steps/conditional branches. -/
public def format {α : Type} (plan : WritePlan α) : String := Id.run do
  let mut lines : List String := [s!"Target: {plan.target}"]
  if !plan.slots.isEmpty then
    let slotLines := plan.slots.toList.mapIdx fun idx s =>
      s!"  slot #{idx}: row={s.rowIndex} {s.modelName}.{s.fieldName} ({reprStr s.source})"
    lines := lines ++ ("Slots:" :: slotLines)
  for step in plan.steps do
    lines := lines ++ [step.format]
  return "\n" |>.intercalate lines

public def map {α β : Type} (f : α → β) (plan : WritePlan α) : WritePlan β :=
  { target := plan.target
    slots := plan.slots
    defaultResolver := plan.defaultResolver
    steps := plan.steps
    expectedCount := plan.expectedCount
    expectedKeys := plan.expectedKeys
    extractRowKey? := plan.extractRowKey?
    hasVersionCheck := plan.hasVersionCheck
    diagnostics? := plan.diagnostics?
    decodeResult := fun rows => (·.map f) <$> plan.decodeResult rows }

public instance : Functor WritePlan where
  map := WritePlan.map

public instance : LawfulFunctor WritePlan where
  map_const := rfl
  id_map plan := by
    cases plan
    show WritePlan.map id _ = _
    unfold WritePlan.map
    congr 1
    funext rows
    change (Array.map id) <$> _ = _
    simp
  comp_map g h plan := by
    cases plan
    show WritePlan.map (h ∘ g) _ = WritePlan.map h (WritePlan.map g _)
    unfold WritePlan.map
    congr 1
    funext rows
    change (Array.map (h ∘ g)) <$> _ = (Array.map h) <$> ((Array.map g) <$> _)
    rw [← comp_map]
    congr 1
    funext arr
    simp [Array.map_map]

end WritePlan

/-- Callback executing a compiled `Statement` (with constant binds) and returning typed `SqlRow`s. -/
public abbrev RowFetcher := Statement → IO (Array SqlRow)

end AppFrame.Repository
