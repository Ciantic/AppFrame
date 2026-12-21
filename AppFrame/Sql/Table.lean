module

public import AppFrame.Sql.Column
public import AppFrame.Sql.Default
public import AppFrame.Relations.Core

namespace AppFrame.Sql

/-- Referential action for foreign keys. -/
public abbrev OnDeleteAction := AppFrame.Relations.OnDeleteAction

/-- Schema definition for a logical SQL table column. -/
public structure ColumnDef where
  name : String
  storage : Except String ColumnStorage
  nullable : Bool := false
  primaryKey : Bool := false
  unique : Bool := false
  isWriteGuard : Bool := false
  defaultSpec : Option DefaultSpec := none
  /-- True when an unannotated `List`/`Array` field gets an implicit empty-collection DDL default. -/
  implicitEmptyCollectionDefault : Bool := false
  /-- Optional backend-specific generated column expression. -/
  generatedSql : Option BackendSql := none
  deriving Repr, BEq

namespace ColumnDef

/-- Construct a `ColumnDef` by resolving `SqlColumn` and nullability for backend `b` and Lean type `α`. -/
public def of (b : Backend) (α : Type) [SqlColumn b α] (name : String)
    (primaryKey : Bool := false)
    (unique : Bool := false)
    (isWriteGuard : Bool := false)
    (defaultSpec : Option DefaultSpec := none)
    (generatedSql : Option BackendSql := none) : ColumnDef where
  name := name
  storage := SqlColumn.storage (b := b) (α := α)
  nullable := SqlColumn.nullable (b := b) (α := α)
  primaryKey := primaryKey
  unique := unique
  isWriteGuard := isWriteGuard
  defaultSpec := defaultSpec
  generatedSql := generatedSql

/-- Whether the column has any declared default specification. -/
public def hasDefault (c : ColumnDef) : Bool :=
  c.defaultSpec.isSome

end ColumnDef

/-- Foreign key constraint on a table. -/
public structure ForeignKey where
  columns : List String
  refTable : String
  refColumns : List String
  onDelete : OnDeleteAction := .noAction
  name : Option String := none
  deriving Repr, BEq

/-- Index definition on a table. -/
public structure Index where
  columns : List String
  unique : Bool := false
  name : Option String := none
  whereSql : Option BackendSql := none
  deriving Repr, BEq

/-- Schema definition for a database table on a specific backend.
`schemaName := none` represents an unqualified table (PostgreSQL uses `"public"` by default;
SQLite rejects explicit `some _` namespaces). -/
public structure TableSchema where
  name : String
  schemaName : Option String := none
  columns : List ColumnDef := []
  primaryKey : List String := []
  writeGuards : List String := []
  uniqueConstraints : List (List String) := []
  indexes : List Index := []
  foreignKeys : List ForeignKey := []
  deriving Repr, BEq

/-- Identifier casing style for table and column names. -/
public inductive NamingStyle where
  | camelCase
  | snakeCase
  deriving Repr, BEq, DecidableEq

/-- Naming configuration used when deriving or emitting `TableSchema`. -/
public structure SchemaNaming where
  columnNaming : NamingStyle := .camelCase
  tableNaming : NamingStyle := .snakeCase
  pluralizeTables : Bool := true
  deriving Repr, BEq

namespace SchemaNaming

/-- Convert a `camelCase` or `PascalCase` identifier to `snake_case`. -/
public def toSnakeCase (s : String) : String := Id.run do
  let mut out := ""
  let chars := s.toList
  for i in [:chars.length] do
    let c := chars[i]!
    if c.isUpper then
      if i > 0 then
        let prev := chars[i - 1]!
        let nextIsLower := i + 1 < chars.length && chars[i + 1]!.isLower
        if prev.isLower || prev.isDigit || (prev.isUpper && nextIsLower) then
          out := out.push '_'
      out := out.push c.toLower
    else
      out := out.push c
  return out

/-- Simple English pluralization for table names. -/
public def pluralize (s : String) : String :=
  if s.endsWith "s" || s.endsWith "x" || s.endsWith "z" || s.endsWith "ch" || s.endsWith "sh" then
    s ++ "es"
  else if s.endsWith "y" && s.length > 1 then
    let prev := s.toList[s.length - 2]!
    if prev == 'a' || prev == 'e' || prev == 'i' || prev == 'o' || prev == 'u' then
      s ++ "s"
    else
      (s.toList.dropLast |> String.ofList) ++ "ies"
  else
    s ++ "s"

public def formatColumnName (cfg : SchemaNaming := {}) (name : String) : String :=
  match cfg.columnNaming with
  | .camelCase => name
  | .snakeCase => toSnakeCase name

public def formatTableName (cfg : SchemaNaming := {}) (name : String) : String :=
  let base :=
    match cfg.tableNaming with
    | .camelCase => name
    | .snakeCase => toSnakeCase name
  if cfg.pluralizeTables then pluralize base else base

end SchemaNaming

/-- Typeclass associating a Lean model type with its `TableSchema` on backend `b` and
optional runtime resolver for user-declared `app` defaults. -/
public class Table (b : Backend) (α : Type) where
  schema : TableSchema
  defaultResolver : DefaultResolver := emptyDefaultResolver

/-- Type-level write-guard column names of a model `M`, emitted by `deriving DbTable`
(and by `deriving DbQueryable` for `@[db_subquery]` models). -/
public class WriteGuards (M : Type) (guards : outParam (List String)) where

end AppFrame.Sql
