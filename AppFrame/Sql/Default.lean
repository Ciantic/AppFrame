module

public import Lean.Data.Name
public import AppFrame.Sql.Target
public import AppFrame.Sql.Value

namespace AppFrame.Sql

/-- Semantic default value source shared across backends. -/
public inductive DefaultValue where
  | text (value : String)
  | integer (value : Int)
  | boolean (value : Bool)
  | now
  | uuidV7
  | app (decl : Lean.Name)
  deriving Repr, BEq, DecidableEq

/-- Per-backend branch inside `DefaultSpec.byBackend`. -/
public inductive DefaultBranch where
  | value (source : DefaultValue)
  | sql (expression : String)
  deriving Repr, BEq, DecidableEq

/-- Data-only default specification attached to a column type or table field via `@[db_default]`. -/
public inductive DefaultSpec where
  | common (source : DefaultValue)
  | byBackend (postgres sqlite : Option DefaultBranch)
  deriving Repr, BEq, DecidableEq

namespace DefaultSpec

/-- Resolve the default branch applicable to `backend`, or `none` if no branch exists for `backend`. -/
public def resolveFor (spec : DefaultSpec) : Backend → Option DefaultBranch
  | .postgres =>
    match spec with
    | .common src => some (.value src)
    | .byBackend pg _ => pg
  | .sqlite =>
    match spec with
    | .common src => some (.value src)
    | .byBackend _ sq => sq

/-- Whether `spec` requires application-side value generation on `backend`. -/
public def requiresAppGeneration (spec : DefaultSpec) (backend : Backend) : Bool :=
  match spec.resolveFor backend with
  | some (.value (.app _)) => true
  | some (.value .now) => backend == .sqlite
  | some (.value .uuidV7) => backend == .sqlite
  | _ => false

/-- Return the `DefaultValue` that requires application-side generation on `backend`, if any. -/
public def appGenerationSource? (spec : DefaultSpec) (backend : Backend) : Option DefaultValue :=
  match spec.resolveFor backend with
  | some (.value v@(.app _)) => some v
  | some (.value .now) => if backend == .sqlite then some .now else none
  | some (.value .uuidV7) => if backend == .sqlite then some .uuidV7 else none
  | _ => none

end DefaultSpec

/-- Runtime resolver for user-declared `app` default actions on a model.
Keyed by target `Backend` and 0-based column ordinal in `TableSchema.columns`. -/
public abbrev DefaultResolver := Backend → Nat → Option (IO SqlValue)

/-- Empty `DefaultResolver` returning `none` for all backends and columns. -/
public def emptyDefaultResolver : DefaultResolver := fun _ _ => none

end AppFrame.Sql
