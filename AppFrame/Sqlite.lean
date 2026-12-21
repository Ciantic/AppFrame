module

public import AppFrame.Dialect
public import AppFrame.Sqlite.Column
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults
public import AppFrame.Sqlite.Ddl
public import AppFrame.Sqlite.Transaction
public import AppFrame.Sqlite.Select
public import AppFrame.Sqlite.Insert
public import AppFrame.Sqlite.Patch
public import AppFrame.Sqlite.Delete
public import AppFrame.Sqlite.Merge

namespace AppFrame.Sql

public def Dialect.sqlite : Dialect .sqlite where
  bindBudget := Target.sqlite.bindBudget
  emitSchemaStatements := Sqlite.Ddl.emitSchemaStatements
  emitSchema := Sqlite.Ddl.emitSchema
  validateQuerySource := Sqlite.Select.validateSource
  renderSelect := fun t src cols q extra limits applyLimit =>
    Sqlite.Select.renderSelect t src cols q extra limits applyLimit
  childPlanner := Sqlite.Select.childPlanner
  encodeTimestamp := fun ts => .int64 <$> Sqlite.timestampToEpochMicros ts
  encodeUuid := fun u => .text u.toLower
  compileInsert := Sqlite.Insert.compileInsert
  compilePatch := Sqlite.Patch.compilePatch
  compileDelete := Sqlite.Delete.compileDelete
  compileMerge := Sqlite.Merge.compileMerge

public instance : AppFrame.DatabaseDialect .sqlite where
  dialect := .sqlite

end AppFrame.Sql
