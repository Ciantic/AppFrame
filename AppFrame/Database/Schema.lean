module

public import AppFrame.Repository.Queryable.Core

namespace AppFrame

open Repository.Queryable (Queryable QuerySource)

/-- Resolve each declared SQL dependency through the model's derived table instance. -/
public class TableModels (models : List Type) where
  tables : List Sql.TableSchema

public instance : TableModels [] := ⟨[]⟩

public instance {M : Type} {rest : List Type} [Sql.Table M] [TableModels rest] :
    TableModels (M :: rest) :=
  ⟨Sql.Table.schema M :: TableModels.tables rest⟩

/-- A table contributes DDL. A subquery contributes a source and its dependencies. -/
public inductive SchemaObject where
  | tableSchema (schema : Sql.TableSchema)
  | querySource (source : QuerySource) (reads : List Sql.TableSchema)

public def SchemaObject.table (M : Type) [Sql.Table M] : SchemaObject :=
  .tableSchema (Sql.Table.schema M)

public def SchemaObject.subquery (M : Type) [Queryable M] (reads : List Type)
    [TableModels reads] : SchemaObject :=
  .querySource (Queryable.source M) (TableModels.tables reads)

/-- Declare each service as a named opaque value to preserve its identity in DbFor. -/
public structure ServiceSchema where
  of ::
  objects : List SchemaObject

namespace ServiceSchema

public def tables (self : ServiceSchema) : List Sql.TableSchema :=
  self.objects.filterMap fun
    | .tableSchema t => some t
    | .querySource .. => none

public def combine (schemas : List ServiceSchema) : ServiceSchema :=
  .of (schemas.flatMap (·.objects))

public def validate (self : ServiceSchema) (slot : Lean.Name) (defaultSchema : Option String) :
    Except String ServiceSchema := do
  let tables := self.tables
  let namespaceOf := fun (t : Sql.TableSchema) =>
    (t.schemaName.filter (· != "")).orElse fun _ => defaultSchema
  for table in tables do
    if (tables.filter fun t => t.name == table.name && namespaceOf t == namespaceOf table).length > 1 then
      throw s!"Duplicate table '{table.name}' in {slot}"
    for fk in table.foreignKeys do
      unless tables.any (fun t => t.name == fk.refTable && namespaceOf t == namespaceOf table) do
        throw s!"Missing table '{fk.refTable}' referenced by '{table.name}' in {slot}"
  let mut seen := []
  for obj in self.objects do
    let .querySource source deps := obj | continue
    let .subquery name _ _ := source
      | throw s!"Expected a subquery for '{source.name}' in {slot}"
    if seen.contains name then throw s!"Duplicate subquery '{name}' in {slot}"
    seen := name :: seen
    for dep in deps do
      unless tables.contains dep do
        throw s!"Missing table '{dep.name}' referenced by '{name}' in {slot}"
  return self

end ServiceSchema
end AppFrame
