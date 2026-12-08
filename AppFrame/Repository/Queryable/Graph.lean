module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Relations
public import AppFrame.Repository.Queryable.Core

namespace AppFrame.Repository.Queryable

open AppFrame.Postgres (SqlRow)

/-- Type-erased metadata for a `Queryable` model registered in a `QueryGraph`. -/
public structure GraphTable where
  private mk ::
  entityName : String
  /-- `@[db_query_permission]` override of the default `{entity}:query` permission. -/
  queryPermission : Option String := none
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

private def addTableIfMissing (g : QueryGraph) (M : Type) [Queryable M] : QueryGraph :=
  let src := Queryable.source M
  if (g.findTable? src.name).isSome then
    g
  else
    let gt : GraphTable :=
      { entityName := Queryable.entityName M
        queryPermission := Queryable.queryPermission M
        source := src
        columns := Queryable.columns M
        decodeProjectionJson := fun row sel inc => do
          let proj ← @Queryable.decodeProjection M _ row sel inc
          pure (@Queryable.projectionToJson M _ proj) }
    { g with tables := g.tables ++ [gt] }

/-- Register a `Queryable` model `M` in the graph. -/
public def addModel (g : QueryGraph) (M : Type) [Queryable M] : QueryGraph :=
  g.addTableIfMissing M

/-- Register an includable `Relation Src Dst` in the graph without re-validating;
for compile-time-validated callers such as `deriving instance HasQueryGraph`. -/
public def addEdge (g : QueryGraph) {Src Dst : Type} [Queryable Src] [Queryable Dst]
    (rel : AppFrame.Relations.Relation Src Dst) : QueryGraph :=
  let srcSource := Queryable.source Src
  let dstSource := Queryable.source Dst
  let g1 := g.addTableIfMissing Src |>.addTableIfMissing Dst
  let edge : GraphRelation :=
    { srcTable := srcSource.name
      dstTable := dstSource.name
      name := rel.name
      cardinality := rel.cardinality
      joinColumns := rel.joinColumns }
  { g1 with relations := g1.relations ++ [edge] }

/-- Register an includable `Relation Src Dst` in the graph, validating that `rel.includable`
is true, `rel.joinColumns` is non-empty, and all referenced join columns exist on both sources. -/
public def addRelation (g : QueryGraph) {Src Dst : Type} [Queryable Src] [Queryable Dst]
    (rel : AppFrame.Relations.Relation Src Dst) : Except String QueryGraph := do
  let srcSource := Queryable.source Src
  let dstSource := Queryable.source Dst
  let srcCols := Queryable.columns Src
  let dstCols := Queryable.columns Dst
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
  .ok (g.addEdge rel)

end QueryGraph

/-- Service-level default `QueryGraph` for a root `Queryable` model `M`,
used by `Lean.FromJson (Query M)` to validate `include` clauses. -/
public class HasQueryGraph (M : Type) where
  graph : QueryGraph

/-- Optional `QueryGraph` resolver for a `Queryable` model `M`:
uses `HasQueryGraph.graph M` when available, otherwise falls back to a single-table graph for `M`. -/
public class OptQueryGraph (M : Type) where
  graph : QueryGraph

public instance (priority := high) {M : Type} [HasQueryGraph M] : OptQueryGraph M where
  graph := HasQueryGraph.graph M

public instance (priority := low) {M : Type} [Queryable M] : OptQueryGraph M where
  graph := QueryGraph.empty.addModel M

end AppFrame.Repository.Queryable
