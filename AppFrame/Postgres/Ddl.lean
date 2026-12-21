module

public import AppFrame.Sql
public import AppFrame.Postgres.Target
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults

namespace AppFrame.Postgres.Ddl

open AppFrame.Sql
open AppFrame.Postgres (quoteDdlTable quoteIdent)

public def onDeleteToSql : OnDeleteAction → String
  | .noAction => "NO ACTION"
  | .restrict => "RESTRICT"
  | .cascade => "CASCADE"
  | .setNull => "SET NULL"
  | .setDefault => "SET DEFAULT"

private def joinIdents (cols : List String) : String :=
  cols.map quoteIdent |> String.intercalate ", "

public def emitColumn (tableName : String) (c : ColumnDef) : Except PlanError String := do
  let storage ← match c.storage with
    | .ok s => pure s
    | .error err => throw (.unsupportedType .postgres tableName c.name err)
  let qName := quoteIdent c.name
  let base := s!"{qName} {storage.ddlType}"
  let genExpr? ← match c.generatedSql with
    | some bsql =>
      match bsql.forBackend .postgres with
      | some expr => pure (some expr)
      | none =>
        throw (.unsupportedFeature .postgres "generated column"
          s!"{tableName}.{c.name} has no PostgreSQL generated column expression")
    | none => pure none
  let generated := match genExpr? with
    | some expr => s!" GENERATED ALWAYS AS ({expr}) STORED"
    | none => ""
  let nullability := if c.nullable then "" else " NOT NULL"
  let defaultExpr? ←
    if genExpr?.isSome then
      if c.defaultSpec.isSome then
        throw (.invalidPlan s!"{tableName}.{c.name} cannot combine a default with a generated column")
      pure none
    else
      Defaults.ddlDefaultExpr? tableName c storage
  let defaultClause := match defaultExpr? with
    | some expr => s!" DEFAULT {expr}"
    | none => ""
  let checkClause := match storage.checkClause? qName with
    | some cond => s!" CHECK ({cond})"
    | none => ""
  return base ++ generated ++ nullability ++ defaultClause ++ checkClause

public def emitForeignKey (t : TableSchema) (fk : ForeignKey) : Except PlanError String := do
  if fk.onDelete == .setDefault then
    for colName in fk.columns do
      if let some col := t.columns.find? (·.name == colName) then
        if let some spec := col.defaultSpec then
          if let .appGen _ := ← Defaults.resolve t.name colName spec then
            throw (.unsupportedFeature .postgres "ON DELETE SET DEFAULT"
              s!"{t.name}.{colName} uses an application-generated default and cannot use ON DELETE SET DEFAULT")
  let fkName := fk.name.getD s!"fk_{t.name}_{String.intercalate "_" fk.columns}"
  return s!"CONSTRAINT {quoteIdent fkName} FOREIGN KEY ({joinIdents fk.columns}) REFERENCES {quoteDdlTable t.schemaName fk.refTable} ({joinIdents fk.refColumns}) ON DELETE {onDeleteToSql fk.onDelete}"

public def emitIndex (schemaName : Option String) (tableName : String) (idx : Index) :
    Except PlanError String := do
  let uniqueKw := if idx.unique then "UNIQUE " else ""
  let idxName := idx.name.getD s!"ix_{tableName}_{String.intercalate "_" idx.columns}"
  let whereClause ← match idx.whereSql with
    | some bsql =>
      match bsql.forBackend .postgres with
      | some cond => pure s!" WHERE {cond}"
      | none =>
        throw (.unsupportedFeature .postgres "partial index"
          s!"index '{idxName}' on '{tableName}' has no PostgreSQL predicate")
    | none => pure ""
  return s!"CREATE {uniqueKw}INDEX IF NOT EXISTS {quoteIdent idxName} ON {quoteDdlTable schemaName tableName} ({joinIdents idx.columns}){whereClause};"

public def emitCreateTableStatements (t : TableSchema) : Except PlanError (List String) := do
  let mut items : List String := []
  for col in t.columns do
    items := items ++ [← emitColumn t.name col]
  if !t.primaryKey.isEmpty then
    items := items ++ [s!"PRIMARY KEY ({joinIdents t.primaryKey})"]
  for uq in t.uniqueConstraints do
    items := items ++ [s!"UNIQUE ({joinIdents uq})"]
  for fk in t.foreignKeys do
    items := items ++ [← emitForeignKey t fk]
  let body := items |> String.intercalate ",\n  "
  let createStmt := s!"CREATE TABLE IF NOT EXISTS {quoteDdlTable t.schemaName t.name} (\n  {body}\n);"
  let mut stmts : List String := [createStmt]
  for idx in t.indexes do
    stmts := stmts ++ [← emitIndex t.schemaName t.name idx]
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

end AppFrame.Postgres.Ddl
