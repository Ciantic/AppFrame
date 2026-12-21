module

public import AppFrame.Dialect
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

public def Dialect.sqlite : Dialect where
  toTarget := .sqlite
  emitSchemaStatements := Sqlite.Ddl.emitSchemaStatements
  emitSchema := Sqlite.Ddl.emitSchema
  validateQuerySource := Sqlite.Select.validateSource
  renderSelect := fun t src cols q extra limits applyLimit =>
    Sqlite.Select.renderSelect t src cols q extra limits applyLimit
  childPlanner := Sqlite.Select.childPlanner
  decodeStorage := Sqlite.decodeStorageValue
  compileInsert := Sqlite.Insert.compileInsert
  compilePatch := Sqlite.Patch.compilePatch
  compileDelete := Sqlite.Delete.compileDelete
  compileMerge := Sqlite.Merge.compileMerge

public instance : AppFrame.DatabaseDialect .sqlite where
  dialect := .sqlite

end AppFrame.Sql
