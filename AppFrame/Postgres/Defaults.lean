module

public import AppFrame.Sql
public import AppFrame.Postgres.Target
public import AppFrame.Postgres.Codec

namespace AppFrame.Postgres.Defaults

open AppFrame.Sql

/-- Escape a string literal for PostgreSQL single-quoted SQL literals. -/
public def escapeSqlString (s : String) : String :=
  "'" ++ s.replace "'" "''" ++ "'"

/-- Resolved PostgreSQL default behavior for a column. -/
public inductive PgDefault where
  /-- Database-evaluated SQL expression (emitted in DDL `DEFAULT` and DML `ELSE` / `SET`). -/
  | sqlExpr (expr : String)
  /-- Application-generated value (no DDL `DEFAULT`; bound via a `GenSlot` at execution time). -/
  | appGen (decl : Lean.Name)
  deriving Repr, BEq

/-- Resolve a `DefaultSpec` for PostgreSQL. Fails with `PlanError.missingDefault` if the spec
uses `byBackend` with no `postgres` branch. -/
public def resolve (modelName fieldName : String) (spec : DefaultSpec) :
    Except PlanError PgDefault := do
  match spec.resolveFor .postgres with
  | none => throw (.missingDefault .postgres modelName fieldName)
  | some (.sql expr) => return .sqlExpr expr
  | some (.value (.text s)) => return .sqlExpr (escapeSqlString s)
  | some (.value (.integer n)) => return .sqlExpr (toString n)
  | some (.value (.boolean b)) => return .sqlExpr (if b then "true" else "false")
  | some (.value .now) => return .sqlExpr "now()"
  | some (.value .uuidV7) => return .sqlExpr "uuidv7()"
  | some (.value (.app decl)) => return .appGen decl

/-- Resolve the DDL `DEFAULT` SQL expression for a column on PostgreSQL, if any.
Application-generated defaults have no DDL `DEFAULT`. -/
public def ddlDefaultExpr? (modelName : String) (col : ColumnDef) :
    Except PlanError (Option String) := do
  match col.defaultSpec with
  | some spec =>
    match ← resolve modelName col.name spec with
    | .sqlExpr expr => return some expr
    | .appGen _ => return none
  | none =>
    if col.implicitEmptyCollectionDefault then
      match toPgTypeKind col.sqlType with
      | .array elem => return some ("'{}'::" ++ elem.toSql ++ "[]")
      | _ => return some "'[]'::jsonb"
    else
      return none

end AppFrame.Postgres.Defaults
