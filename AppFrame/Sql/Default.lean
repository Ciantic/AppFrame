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
  | byBackend (branches : List (Backend × DefaultBranch))
  deriving Repr, BEq, DecidableEq

namespace DefaultSpec

/-- Resolve the default branch applicable to `backend`, or `none` if no branch exists for `backend`. -/
public def resolveFor (spec : DefaultSpec) (backend : Backend) : Option DefaultBranch :=
  match spec with
  | .common src => some (.value src)
  | .byBackend branches => branches.lookup backend

end DefaultSpec

/-- Runtime resolver for user-declared `app` default actions on a model.
Keyed by target `Backend` and 0-based column ordinal in `TableSchema.columns`. -/
public abbrev DefaultResolver := Backend → Nat → Option (IO SqlValue)

/-- Empty `DefaultResolver` returning `none` for all backends and columns. -/
public def emptyDefaultResolver : DefaultResolver := fun _ _ => none

end AppFrame.Sql
