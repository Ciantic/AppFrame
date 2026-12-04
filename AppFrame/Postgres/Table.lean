module

public import AppFrame.Postgres.Column

namespace AppFrame.Postgres

/-- Referential action for foreign keys. -/
public inductive OnDeleteAction where
  | noAction
  | restrict
  | cascade
  | setNull
  | setDefault
  deriving Repr, BEq, DecidableEq

namespace OnDeleteAction

public def toSql : OnDeleteAction → String
  | .noAction => "NO ACTION"
  | .restrict => "RESTRICT"
  | .cascade => "CASCADE"
  | .setNull => "SET NULL"
  | .setDefault => "SET DEFAULT"

public instance : ToString OnDeleteAction where
  toString := toSql

end OnDeleteAction

/-- Foreign key constraint on a PostgreSQL table. -/
public structure ForeignKey where
  columns : List String
  refTable : String
  refColumns : List String
  onDelete : OnDeleteAction := .noAction
  name : Option String := none
  deriving Repr, BEq

/-- Index definition on a PostgreSQL table. -/
public structure Index where
  columns : List String
  unique : Bool := false
  name : Option String := none
  whereSql : Option String := none
  deriving Repr, BEq

/-- Schema definition for a PostgreSQL table. -/
public structure TableSchema where
  name : String
  schemaName : String := "public"
  columns : List ColumnDef := []
  primaryKey : List String := []
  ownerTenantColumn : Option String := none
  rlsEnabled : Bool := false
  uniqueConstraints : List (List String) := []
  indexes : List Index := []
  foreignKeys : List ForeignKey := []
  deriving Repr, BEq

/-- Identifier casing style for PostgreSQL table and column names. -/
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

/-- Typeclass associating a Lean model type with its PostgreSQL `TableSchema`. -/
public class Table (α : Type) where
  schema : TableSchema

end AppFrame.Postgres
