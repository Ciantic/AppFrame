module

public import AppFrame.Sql
public import AppFrame.Sqlite.Target
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults

namespace AppFrame.Sqlite.Ddl

open AppFrame.Sql
open AppFrame.Sqlite (physicalType quoteIdent quoteTable)

public def onDeleteToSql : OnDeleteAction → String
  | .noAction => "NO ACTION"
  | .restrict => "RESTRICT"
  | .cascade => "CASCADE"
  | .setNull => "SET NULL"
  | .setDefault => "SET DEFAULT"

private def joinIdents (cols : List String) : String :=
  cols.map quoteIdent |> String.intercalate ", "

private def columnCheckClause? (c : ColumnDef) : Option String :=
  let q := quoteIdent c.name
  let wrapNullable (cond : String) : String :=
    if c.nullable then s!"({q} IS NULL OR ({cond}))" else cond
  match c.sqlType with
  | .boolean => some (s!" CHECK ({wrapNullable s!"{q} IN (0, 1)"})")
  | .int16 => some (s!" CHECK ({wrapNullable s!"{q} BETWEEN -32768 AND 32767"})")
  | .int32 => some (s!" CHECK ({wrapNullable s!"{q} BETWEEN -2147483648 AND 2147483647"})")
  | .json | .jsonb => some (s!" CHECK ({wrapNullable s!"json_valid({q})"})")
  | .array _ => some (s!" CHECK ({wrapNullable s!"json_valid({q}) AND json_type({q}) = 'array'"})")
  | _ => none

public def emitColumn (tableName : String) (pkCols : List String) (c : ColumnDef) :
    Except PlanError String := do
  let physTy ← physicalType tableName c.name c.sqlType
  let base := s!"{quoteIdent c.name} {physTy}"
  let genExpr? ← match c.generatedSql with
    | some bsql =>
      match bsql.forBackend .sqlite with
      | some expr => pure (some expr)
      | none =>
        throw (.unsupportedFeature .sqlite "generated column"
          s!"{tableName}.{c.name} has no SQLite generated column expression")
    | none => pure none
  let generated := match genExpr? with
    | some expr => s!" GENERATED ALWAYS AS ({expr}) STORED"
    | none => ""
  -- SQLite allows NULL in non-INTEGER PRIMARY KEY columns unless NOT NULL is explicit.
  let mustBeNotNull := !c.nullable || c.primaryKey || pkCols.contains c.name
  let nullability := if mustBeNotNull then " NOT NULL" else ""
  let defaultExpr? ←
    if genExpr?.isSome then
      if c.defaultSpec.isSome then
        throw (.invalidPlan s!"{tableName}.{c.name} cannot combine a default with a generated column")
      pure none
    else
      Defaults.ddlDefaultExpr? tableName c
  let defaultClause := match defaultExpr? with
    | some expr => s!" DEFAULT {expr}"
    | none => ""
  let checkClause := (columnCheckClause? c).getD ""
  return base ++ generated ++ nullability ++ defaultClause ++ checkClause

public def emitForeignKey (t : TableSchema) (fk : ForeignKey) : Except PlanError String := do
  if fk.onDelete == .setDefault then
    for colName in fk.columns do
      if let some col := t.columns.find? (·.name == colName) then
        if let some spec := col.defaultSpec then
          if let .appGen _ := ← Defaults.resolve t.name colName spec then
            throw (.unsupportedFeature .sqlite "ON DELETE SET DEFAULT"
              s!"{t.name}.{colName} uses an application-generated default on SQLite and cannot use ON DELETE SET DEFAULT")
  let fkName := fk.name.getD s!"fk_{t.name}_{String.intercalate "_" fk.columns}"
  return s!"CONSTRAINT {quoteIdent fkName} FOREIGN KEY ({joinIdents fk.columns}) REFERENCES {quoteIdent fk.refTable} ({joinIdents fk.refColumns}) ON DELETE {onDeleteToSql fk.onDelete}"

public def emitIndex (tableName : String) (idx : Index) : Except PlanError String := do
  let uniqueKw := if idx.unique then "UNIQUE " else ""
  let idxName := idx.name.getD s!"ix_{tableName}_{String.intercalate "_" idx.columns}"
  let whereClause ← match idx.whereSql with
    | some bsql =>
      match bsql.forBackend .sqlite with
      | some cond => pure s!" WHERE {cond}"
      | none =>
        throw (.unsupportedFeature .sqlite "partial index"
          s!"index '{idxName}' on '{tableName}' has no SQLite predicate")
    | none => pure ""
  return s!"CREATE {uniqueKw}INDEX IF NOT EXISTS {quoteIdent idxName} ON {quoteIdent tableName} ({joinIdents idx.columns}){whereClause};"

public def emitCreateTableStatements (t : TableSchema) : Except PlanError (List String) := do
  let tblIdent ← quoteTable t
  if t.rlsEnabled then
    throw (.unsupportedFeature .sqlite "row-level security"
      s!"table '{t.name}' enables PostgreSQL row-level security, which SQLite does not support")
  let mut items : List String := []
  for col in t.columns do
    items := items ++ [← emitColumn t.name t.primaryKey col]
  if !t.primaryKey.isEmpty then
    items := items ++ [s!"PRIMARY KEY ({joinIdents t.primaryKey})"]
  for uq in t.uniqueConstraints do
    items := items ++ [s!"UNIQUE ({joinIdents uq})"]
  for fk in t.foreignKeys do
    items := items ++ [← emitForeignKey t fk]
  let body := items |> String.intercalate ",\n  "
  let createStmt := s!"CREATE TABLE IF NOT EXISTS {tblIdent} (\n  {body}\n) STRICT;"
  let mut stmts : List String := [createStmt]
  for idx in t.indexes do
    stmts := stmts ++ [← emitIndex t.name idx]
  return stmts

public def emitCreateTable (t : TableSchema) : Except PlanError String := do
  let stmts ← emitCreateTableStatements t
  return stmts |> String.intercalate "\n"

public def emitSchemaStatements (tables : List TableSchema) : Except PlanError (List String) := do
  let mut out : List String := []
  for t in tables do
    let stmts ← emitCreateTableStatements t
    out := out ++ stmts
  return out

public def emitSchema (tables : List TableSchema) : Except PlanError String := do
  let mut parts : List String := []
  for t in tables do
    parts := parts ++ [← emitCreateTable t]
  return parts |> String.intercalate "\n\n"

end AppFrame.Sqlite.Ddl
