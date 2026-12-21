module

public import AppFrame.Repository.Queryable.Core

namespace AppFrame

open Repository.Queryable (Queryable QuerySource)

/-- A table contributes DDL. A subquery contributes a source and its dependencies. -/
public inductive SchemaObject where
  | tableSchema (schema : Sql.TableSchema)
  | querySource (source : QuerySource)

public def SchemaObject.table {b : Sql.Backend} (M : Type) [Sql.Table b M] : SchemaObject :=
  .tableSchema (Sql.Table.schema b M)

public def SchemaObject.subquery {b : Sql.Backend} (M : Type) [Queryable b M] : SchemaObject :=
  .querySource (Queryable.source b M)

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
    let .querySource source := obj | continue
    let .subquery name _ deps _ := source
      | throw s!"Expected a subquery for '{source.name}' in {slot}"
    if seen.contains name then throw s!"Duplicate subquery '{name}' in {slot}"
    seen := name :: seen
    for dep in deps do
      unless tables.contains dep do
        throw s!"Missing table '{dep.name}' referenced by '{name}' in {slot}"
  return self

end ServiceSchema
end AppFrame
