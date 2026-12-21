module

namespace AppFrame.Sql

/-- Stable, case-sensitive dialect identifier used by model attributes and compiled plans. -/
public structure Backend where
  name : String
  deriving Repr, BEq, DecidableEq, Hashable

namespace Backend

public def displayName (b : Backend) : String := b.name

public instance : ToString Backend where
  toString := name

end Backend

/-- Compilation target specifying the database backend and parameter bind budget. -/
public structure Target where
  backend : Backend
  bindBudget : Nat
  deriving Repr, BEq, DecidableEq

namespace Target

public instance : ToString Target where
  toString t := s!"{t.backend} (bindBudget := {t.bindBudget})"

end Target

/-- Structured error raised during target validation or SQL plan compilation. -/
public inductive PlanError where
  | targetMismatch (expected : Backend) (actual : Backend)
  | unsupportedFeature (backend : Backend) (feature : String) (detail : String)
  | unsupportedType (backend : Backend) (model : String) (field : String) (detail : String)
  | unsupportedOperator (backend : Backend) (model : String) (field : String) (op : String)
  | missingDefault (backend : Backend) (model : String) (field : String)
  | missingSubqueryVariant (backend : Backend) (model : String)
  | bindBudgetExceeded (backend : Backend) (actual : Nat) (limit : Nat)
  | invalidPlan (detail : String)
  deriving Repr, BEq

namespace PlanError

public def toString : PlanError → String
  | .targetMismatch expected actual =>
    s!"Target mismatch: plan compiled for {expected.displayName}, but handle targets {actual.displayName}."
  | .unsupportedFeature backend feature detail =>
    s!"{backend.displayName} does not support {feature}: {detail}"
  | .unsupportedType backend model field detail =>
    s!"{model}.{field} uses a type unsupported on {backend.displayName}: {detail}"
  | .unsupportedOperator backend model field op =>
    s!"{model}.{field} uses operator '{op}', which is unsupported on {backend.displayName}."
  | .missingDefault backend model field =>
    s!"{model}.{field} has no {backend.displayName} default."
  | .missingSubqueryVariant backend model =>
    s!"{model} has no {backend.displayName} subquery variant."
  | .bindBudgetExceeded backend actual limit =>
    s!"Statement for {backend.displayName} requires {actual} bind parameters, exceeding budget {limit}."
  | .invalidPlan detail =>
    detail

public instance : ToString PlanError where
  toString := PlanError.toString

end PlanError

/-- Backend-specific raw SQL snippets keyed by engine. -/
public structure BackendSql where
  variants : List (Backend × String)
  deriving Repr, BEq, DecidableEq

namespace BackendSql

public def forBackend (b : BackendSql) (id : Backend) : Option String :=
  b.variants.lookup id

public def isEmpty (b : BackendSql) : Bool := b.variants.isEmpty

end BackendSql

end AppFrame.Sql
