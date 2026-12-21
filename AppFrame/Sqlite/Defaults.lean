module

public import AppFrame.Sql
public import AppFrame.Sqlite.Target

namespace AppFrame.Sqlite.Defaults

open AppFrame.Sql

/-- Escape a string literal for SQLite single-quoted SQL literals. -/
public def escapeSqlString (s : String) : String :=
  "'" ++ s.replace "'" "''" ++ "'"

/-- Resolved SQLite default behavior for a column. -/
public inductive SqliteDefault where
  /-- Database-evaluated SQL default (emitted in DDL `DEFAULT`). -/
  | sqlExpr (expr : String)
  /-- Raw SQL expression from `byBackend (sqlite := sql "...")` (requires parens in SQLite DDL). -/
  | rawSqlExpr (expr : String)
  /-- Application-generated value (no DDL `DEFAULT`; bound via a `GenSlot` at execution time). -/
  | appGen (source : DefaultValue)
  deriving Repr, BEq

/-- Resolve a `DefaultSpec` for SQLite. Fails with `PlanError.missingDefault` if the spec
uses `byBackend` with no `sqlite` branch. -/
public def resolve (modelName fieldName : String) (spec : DefaultSpec) :
    Except PlanError SqliteDefault := do
  match spec.resolveFor .sqlite with
  | none => throw (.missingDefault .sqlite modelName fieldName)
  | some (.sql expr) => return .rawSqlExpr expr
  | some (.value (.text s)) => return .sqlExpr (escapeSqlString s)
  | some (.value (.integer n)) => return .sqlExpr (toString n)
  | some (.value (.boolean b)) => return .sqlExpr (if b then "1" else "0")
  | some (.value .now) => return .appGen .now
  | some (.value .uuidV7) => return .appGen .uuidV7
  | some (.value (.app decl)) => return .appGen (.app decl)

/-- Resolve the DDL `DEFAULT` clause expression for a column on SQLite, if any.
Application-generated defaults have no DDL `DEFAULT`. -/
public def ddlDefaultExpr? (modelName : String) (col : ColumnDef) (storage : ColumnStorage) :
    Except PlanError (Option String) := do
  match col.defaultSpec with
  | some spec =>
    match ← resolve modelName col.name spec with
    | .sqlExpr expr => return some expr
    | .rawSqlExpr expr => return some s!"({expr})"
    | .appGen _ => return none
  | none =>
    if col.implicitEmptyCollectionDefault then
      return some (storage.emptyCollectionDefault?.getD "'[]'")
    else
      return none

end AppFrame.Sqlite.Defaults
