module

public import AppFrame.Postgres.Table

namespace AppFrame.Postgres.Ddl

public def quoteIdent (s : String) : String :=
  "\"" ++ s ++ "\""

public def quoteTable (schemaName tableName : String) : String :=
  quoteIdent schemaName ++ "." ++ quoteIdent tableName

private def joinIdents (cols : List String) : String :=
  cols.map quoteIdent |> String.intercalate ", "

public def emitColumn (c : ColumnDef) : String :=
  let base := s!"{quoteIdent c.name} {c.pgType.toSql}"
  let generated := match c.generatedSql with
    | some expr => s!" GENERATED ALWAYS AS ({expr}) STORED"
    | none => ""
  let nullability := if c.nullable then "" else " NOT NULL"
  let defaultClause := match c.defaultSql, c.generatedSql with
    | some expr, none => s!" DEFAULT {expr}"
    | _, _ => ""
  base ++ generated ++ nullability ++ defaultClause

public def emitForeignKey (schemaName tableName : String) (fk : ForeignKey) : String :=
  let fkName := fk.name.getD s!"fk_{tableName}_{String.intercalate "_" fk.columns}"
  s!"CONSTRAINT {quoteIdent fkName} FOREIGN KEY ({joinIdents fk.columns}) REFERENCES {quoteTable schemaName fk.refTable} ({joinIdents fk.refColumns}) ON DELETE {fk.onDelete.toSql}"

public def emitIndex (schemaName tableName : String) (idx : Index) : String :=
  let uniqueKw := if idx.unique then "UNIQUE " else ""
  let idxName := idx.name.getD s!"ix_{tableName}_{String.intercalate "_" idx.columns}"
  let whereClause := match idx.whereSql with
    | some cond => s!" WHERE {cond}"
    | none => ""
  s!"CREATE {uniqueKw}INDEX IF NOT EXISTS {quoteIdent idxName} ON {quoteTable schemaName tableName} ({joinIdents idx.columns}){whereClause};"

public def emitCreateTableStatements (t : TableSchema) : List String := Id.run do
  let mut items : List String := t.columns.map emitColumn
  if !t.primaryKey.isEmpty then
    items := items ++ [s!"PRIMARY KEY ({joinIdents t.primaryKey})"]
  for uq in t.uniqueConstraints do
    items := items ++ [s!"UNIQUE ({joinIdents uq})"]
  for fk in t.foreignKeys do
    items := items ++ [emitForeignKey t.schemaName t.name fk]
  let body := items |> String.intercalate ",\n  "
  let createStmt := s!"CREATE TABLE IF NOT EXISTS {quoteTable t.schemaName t.name} (\n  {body}\n);"
  let mut stmts : List String := [createStmt]
  for idx in t.indexes do
    stmts := stmts ++ [emitIndex t.schemaName t.name idx]
  if t.rlsEnabled then
    stmts := stmts ++ [s!"ALTER TABLE {quoteTable t.schemaName t.name} ENABLE ROW LEVEL SECURITY;"]
  return stmts

public def emitCreateTable (t : TableSchema) : String :=
  emitCreateTableStatements t |> String.intercalate "\n"

public def emitSchemaStatements (tables : List TableSchema) : List String :=
  tables.flatMap emitCreateTableStatements

public def emitSchema (tables : List TableSchema) : String :=
  tables.map emitCreateTable |> String.intercalate "\n\n"

end AppFrame.Postgres.Ddl
