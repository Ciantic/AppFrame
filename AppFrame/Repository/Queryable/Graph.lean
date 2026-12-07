module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Relations
public import AppFrame.Repository.Queryable.Core

namespace AppFrame.Repository.Queryable

open AppFrame.Postgres (SqlRow TableSchema)

/-- Type-erased metadata for a `Queryable` model registered in a `QueryGraph`. -/
public structure GraphTable where
  private mk ::
  entityName : String
  table : TableSchema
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
  g.tables.find? fun t => t.table.name == tableName

public def findRelation? (g : QueryGraph) (srcTable relName : String) : Option GraphRelation :=
  g.relations.find? fun r => r.srcTable == srcTable && r.name == relName

/-- Return all outgoing includable relations registered for `srcTable`. -/
public def relationsFrom (g : QueryGraph) (srcTable : String) : List GraphRelation :=
  g.relations.filter fun r => r.srcTable == srcTable

private def addTableIfMissing (g : QueryGraph) (M : Type) [Queryable M] : QueryGraph :=
  let schema := Queryable.table M
  if (g.findTable? schema.name).isSome then
    g
  else
    let gt : GraphTable :=
      { entityName := Queryable.entityName M
        table := schema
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
  let srcSchema := Queryable.table Src
  let dstSchema := Queryable.table Dst
  let g1 := g.addTableIfMissing Src |>.addTableIfMissing Dst
  let edge : GraphRelation :=
    { srcTable := srcSchema.name
      dstTable := dstSchema.name
      name := rel.name
      cardinality := rel.cardinality
      joinColumns := rel.joinColumns }
  { g1 with relations := g1.relations ++ [edge] }

/-- Register an includable `Relation Src Dst` in the graph, validating that `rel.includable`
is true, `rel.joinColumns` is non-empty, and all referenced join columns exist on both tables. -/
public def addRelation (g : QueryGraph) {Src Dst : Type} [Queryable Src] [Queryable Dst]
    (rel : AppFrame.Relations.Relation Src Dst) : Except String QueryGraph := do
  if !rel.includable then
    .error s!"relation '{rel.name}' on '{(Queryable.table Src).name}' is not marked includable"
  if rel.joinColumns.isEmpty then
    .error s!"relation '{rel.name}' on '{(Queryable.table Src).name}' has no joinColumns"
  let srcSchema := Queryable.table Src
  let dstSchema := Queryable.table Dst
  for (localCol, targetCol) in rel.joinColumns do
    if !(srcSchema.columns.any fun c => c.name == localCol) then
      .error s!"relation '{rel.name}': unknown local join column '{localCol}' on '{srcSchema.name}'"
    if !(dstSchema.columns.any fun c => c.name == targetCol) then
      .error s!"relation '{rel.name}': unknown target join column '{targetCol}' on '{dstSchema.name}'"
  if (g.findRelation? srcSchema.name rel.name).isSome then
    .error s!"duplicate relation '{rel.name}' on '{srcSchema.name}'"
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
