module

namespace AppFrame.Sql

/-- Target SQL database engine. -/
public inductive Backend where
  | postgres
  | sqlite
  deriving Repr, BEq, DecidableEq

namespace Backend

public def name : Backend → String
  | .postgres => "postgres"
  | .sqlite => "sqlite"

public def displayName : Backend → String
  | .postgres => "PostgreSQL"
  | .sqlite => "SQLite"

public instance : ToString Backend where
  toString := name

end Backend

/-- Compilation target specifying the database backend and parameter bind budget. -/
public structure Target where
  backend : Backend
  bindBudget : Nat
  deriving Repr, BEq, DecidableEq

namespace Target

/-- Default PostgreSQL target with 65,535 parameter bind budget. -/
public def postgres : Target :=
  { backend := .postgres, bindBudget := 65535 }

/-- Default SQLite target with conservative 999 parameter bind budget. -/
public def sqlite : Target :=
  { backend := .sqlite, bindBudget := 999 }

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
  postgres : Option String := none
  sqlite : Option String := none
  deriving Repr, BEq, DecidableEq

namespace BackendSql

public def forBackend (b : BackendSql) : Backend → Option String
  | .postgres => b.postgres
  | .sqlite => b.sqlite

public def isEmpty (b : BackendSql) : Bool :=
  b.postgres.isNone && b.sqlite.isNone

end BackendSql

end AppFrame.Sql
