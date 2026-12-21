module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Relations
public import AppFrame.Repository.Queryable.Core

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (SqlRow)

/-- Type-erased metadata for a `Queryable` model registered in a `QueryGraph`. -/
public structure GraphTable where
  private mk ::
  entityName : String
  /-- `@[db_query_permission]` overrides of the default `{entity}:query` permission. -/
  queryPermissions : List String := []
  source : QuerySource
  columns : List ColMeta
  decodeProjectionJson : SqlRow → List String → List (String × Lean.Json) → Except String Lean.Json

/-- Type-erased relation edge connecting two `GraphTable`s in a `QueryGraph`. -/
public structure GraphRelation where
  private mk ::
  srcTable : String
  dstTable : String
  name : String
  cardinality : AppFrame.Relations.Cardinality
  joinColumns : List (String × String)
  deriving Repr, BEq

/-- Service-level registry of `Queryable` models and their includable `Relation` edges.
Keeps individual model modules acyclic while enabling nested `include` validation and execution. -/
public structure QueryGraph where
  private mk ::
  private tables : List GraphTable := []
  private relations : List GraphRelation := []

namespace QueryGraph

public def empty : QueryGraph := {}

public instance : Inhabited QueryGraph where
  default := empty

public def findTable? (g : QueryGraph) (tableName : String) : Option GraphTable :=
  g.tables.find? fun t => t.source.name == tableName

public def findRelation? (g : QueryGraph) (srcTable relName : String) : Option GraphRelation :=
  g.relations.find? fun r => r.srcTable == srcTable && r.name == relName

/-- Return all outgoing includable relations registered for `srcTable`. -/
public def relationsFrom (g : QueryGraph) (srcTable : String) : List GraphRelation :=
  g.relations.filter fun r => r.srcTable == srcTable

private def addTableIfMissing {b : AppFrame.Sql.Backend} (g : QueryGraph) (M : Type) [Queryable b M] : QueryGraph :=
  let src := Queryable.source b M
  if (g.findTable? src.name).isSome then
    g
  else
    let gt : GraphTable :=
      { entityName := QueryableMeta.entityName M
        queryPermissions := QueryableMeta.queryPermissions M
        source := src
        columns := Queryable.columns b M
        decodeProjectionJson := fun row sel inc => do
          let proj ← @Queryable.decodeProjection b M _ row sel inc
          pure (@QueryableMeta.projectionToJson M _ proj) }
    { g with tables := g.tables ++ [gt] }

/-- Register a `Queryable` model `M` in the graph. -/
public def addModel {b : AppFrame.Sql.Backend} (g : QueryGraph) (M : Type) [Queryable b M] : QueryGraph :=
  g.addTableIfMissing (b := b) M

/-- Register an includable `Relation Src Dst` in the graph without re-validating;
for compile-time-validated callers such as `deriving instance HasQueryGraph`. -/
public def addEdge {b : AppFrame.Sql.Backend} (g : QueryGraph) {Src Dst : Type} [Queryable b Src] [Queryable b Dst]
    (rel : AppFrame.Relations.Relation Src Dst) : QueryGraph :=
  let srcSource := Queryable.source b Src
  let dstSource := Queryable.source b Dst
  let g1 := g.addTableIfMissing (b := b) Src |>.addTableIfMissing (b := b) Dst
  let edge : GraphRelation :=
    { srcTable := srcSource.name
      dstTable := dstSource.name
      name := rel.name
      cardinality := rel.cardinality
      joinColumns := rel.joinColumns }
  { g1 with relations := g1.relations ++ [edge] }

/-- Register an includable `Relation Src Dst` in the graph, validating that `rel.includable`
is true, `rel.joinColumns` is non-empty, and all referenced join columns exist on both sources. -/
public def addRelation {b : AppFrame.Sql.Backend} (g : QueryGraph) {Src Dst : Type} [Queryable b Src] [Queryable b Dst]
    (rel : AppFrame.Relations.Relation Src Dst) : Except String QueryGraph := do
  let srcSource := Queryable.source b Src
  let dstSource := Queryable.source b Dst
  let srcCols := Queryable.columns b Src
  let dstCols := Queryable.columns b Dst
  if !rel.includable then
    .error s!"relation '{rel.name}' on '{srcSource.name}' is not marked includable"
  if rel.joinColumns.isEmpty then
    .error s!"relation '{rel.name}' on '{srcSource.name}' has no joinColumns"
  for (localCol, targetCol) in rel.joinColumns do
    if !(srcCols.any fun c => c.name == localCol) then
      .error s!"relation '{rel.name}': unknown local join column '{localCol}' on '{srcSource.name}'"
    if !(dstCols.any fun c => c.name == targetCol) then
      .error s!"relation '{rel.name}': unknown target join column '{targetCol}' on '{dstSource.name}'"
  if (g.findRelation? srcSource.name rel.name).isSome then
    .error s!"duplicate relation '{rel.name}' on '{srcSource.name}'"
  .ok (g.addEdge (b := b) rel)

end QueryGraph

/-- Service-level default `QueryGraph` for a root `Queryable` model `M` on backend `b`. -/
public class HasQueryGraph (b : AppFrame.Sql.Backend) (M : Type) where
  graph : QueryGraph

/-- Optional `QueryGraph` resolver for a `Queryable` model `M` on backend `b`:
uses `HasQueryGraph.graph b M` when available, otherwise falls back to a single-table graph for `M`. -/
public class OptQueryGraph (b : AppFrame.Sql.Backend) (M : Type) where
  graph : QueryGraph

public instance (priority := high) {b : AppFrame.Sql.Backend} {M : Type} [HasQueryGraph b M] :
    OptQueryGraph b M where
  graph := HasQueryGraph.graph b M

public instance (priority := low) {b : AppFrame.Sql.Backend} {M : Type} [Queryable b M] :
    OptQueryGraph b M where
  graph := QueryGraph.empty.addModel (b := b) M

end AppFrame.Repository.Queryable
