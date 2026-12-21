module

public import AppFrame.Dialect
public import AppFrame.Postgres.Column
public import AppFrame.Postgres.Codec
public import AppFrame.Postgres.Defaults
public import AppFrame.Postgres.Ddl
public import AppFrame.Postgres.Transaction
public import AppFrame.Postgres.Select
public import AppFrame.Postgres.Insert
public import AppFrame.Postgres.Patch
public import AppFrame.Postgres.Delete
public import AppFrame.Postgres.Merge

namespace AppFrame.Sql

public def Dialect.postgres : Dialect .postgres where
  bindBudget := Target.postgres.bindBudget
  emitSchemaStatements := Postgres.Ddl.emitSchemaStatements
  emitSchema := Postgres.Ddl.emitSchema
  validateQuerySource := Postgres.Select.validateSource
  renderSelect := fun t src cols q extra limits applyLimit =>
    Postgres.Select.renderSelect t src cols q extra limits applyLimit
  childPlanner := Postgres.Select.childPlanner
  encodeTimestamp := fun ts => .ok (.timestamp (formatTimestampUtc ts))
  encodeUuid := fun u => .uuid u.toLower
  compileInsert := Postgres.Insert.compileInsert
  compilePatch := Postgres.Patch.compilePatch
  compileDelete := Postgres.Delete.compileDelete
  compileMerge := Postgres.Merge.compileMerge

public instance : AppFrame.DatabaseDialect .postgres where
  dialect := .postgres
  defaultSchema := some "public"

end AppFrame.Sql
