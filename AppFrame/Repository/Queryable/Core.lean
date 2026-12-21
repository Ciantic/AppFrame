module

public import AppFrame.Repository.Queryable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Relations
public import AppFrame.Schema.Core
public import AppFrame.Repository.Present

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (BackendSql SqlRow SqlType SqlTypeKind SqlValue ToSqlValue TableSchema toSqlValue)

/-- Typeclass connecting a `DbTable` or `@[db_subquery]` model `M` to its derived query metadata,
field enums, projection type, and row decoders. -/
public class Queryable (M : Type) where
  Field : Type
  OrderField : Type
  Projection : Type
  entityName : String
  /-- Optional `scope:action` permissions overriding the default `{entity}:query`
  authorization requirement for this model. Empty means `{entity}:query`.
  Set by `@[db_query_permission ...]`. -/
  queryPermissions : List String := []
  source : QuerySource
  columns : List ColMeta
  fieldToName : Field → String
  orderFieldToName : OrderField → String
  decodeRow : SqlRow → Except String M
  decodeProjection : SqlRow → List String → List (String × Lean.Json) → Except String Projection
  projectionToJson : Projection → Lean.Json

public instance {M : Type} [Queryable M] : Lean.ToJson (Queryable.Projection M) where
  toJson := Queryable.projectionToJson

/-- Marker class emitted by `deriving DbQueryable` when every write-guard column on `M`
allows `eq` or `any` filtering (required for scoped query routes). -/
public class WriteGuardsFilterable (M : Type) where

/-- Typed filter expression for model `M`. -/
public structure Filter (M : Type) where
  private mk ::
  private raw : RawFilter
  deriving Repr, BEq

namespace Filter

public def and (children : List (Filter M)) : Filter M :=
  { raw := .and (children.map (·.raw)) }

public def or (children : List (Filter M)) : Filter M :=
  { raw := .or (children.map (·.raw)) }

end Filter

/-- Typed `ORDER BY` term for model `M`. -/
public structure OrderTerm (M : Type) where
  private mk ::
  private raw : RawOrderTerm
  deriving Repr, BEq

namespace OrderTerm

public def OrderTerm.asc [Queryable M] (f : Queryable.OrderField M) : OrderTerm M :=
  { raw := { field := Queryable.orderFieldToName f, dir := .asc } }

public def OrderTerm.desc [Queryable M] (f : Queryable.OrderField M) : OrderTerm M :=
  { raw := { field := Queryable.orderFieldToName f, dir := .desc } }

end OrderTerm

/-- Typed query builder for model `M`. -/
public structure Query (M : Type) where
  raw : RawQuery := default
  deriving Repr, BEq, Inhabited

namespace Query

public def empty {M : Type} : Query M := { raw := default }

@[expose]
public def select [Queryable M] (q : Query M) (fields : List (Queryable.Field M)) : Query M :=
  { raw := q.raw.withSelect (some (fields.map Queryable.fieldToName)) }

public def filter (q : Query M) (f : Filter M) : Query M :=
  { raw := q.raw.withFilters (q.raw.filters ++ [f.raw]) }

public def filters (q : Query M) (fs : List (Filter M)) : Query M :=
  { raw := q.raw.withFilters (q.raw.filters ++ fs.map (·.raw)) }

public def orderBy (q : Query M) (terms : List (OrderTerm M)) : Query M :=
  { raw := q.raw.withOrderBy (q.raw.orderBy ++ terms.map (·.raw)) }

public def limit (q : Query M) (n : Nat) : Query M :=
  { raw := q.raw.withLimit (some n) }

public def offset (q : Query M) (n : Nat) : Query M :=
  { raw := q.raw.withOffset (some n) }

@[expose]
public def includeRef [Queryable Dst] (q : Query M) (rel : AppFrame.Relations.Relation M Dst)
    (select : Option (List (Queryable.Field Dst)) := none)
    (nested : List (String × RawInclude) := []) : Query M :=
  let selNames := select.map (·.map Queryable.fieldToName)
  let inc : RawInclude := .ref selNames nested
  { raw := q.raw.withIncludes (q.raw.includes ++ [(rel.name, inc)]) }

public def includeMany (q : Query M) (rel : AppFrame.Relations.Relation M Dst)
    (child : Query Dst) : Query M :=
  let inc : RawInclude := .many child.raw
  { raw := q.raw.withIncludes (q.raw.includes ++ [(rel.name, inc)]) }

end Query

private partial def collectColumnValues (α : Type) [Lean.FromJson α] (column : String)
    (underOr : Bool) (f : RawFilter) (acc : Bool × Array α) : Except String (Bool × Array α) :=
  match f with
  | .and children =>
    children.foldlM (fun st child => collectColumnValues α column underOr child st) acc
  | .or children =>
    children.foldlM (fun st child => collectColumnValues α column true child st) acc
  | .leaf field op value =>
    if field != column then
      .ok acc
    else if underOr then
      .error s!"filter on `{column}` cannot appear under `or`"
    else
      let (_, values) := acc
      match op, value with
      | .eq, .scalar j _ =>
        match (Lean.fromJson? j : Except String α) with
        | .ok v => .ok (true, values.push v)
        | .error err => .error s!"invalid filter value for `{column}`: {err}"
      | .eq, _ =>
        .error s!"filter on `{column}` has no value"
      | .any, .list js _ _ =>
        if js.isEmpty then
          .error s!"filter on `{column}` has no value"
        else do
          let mut next := values
          for item in js do
            match (Lean.fromJson? item : Except String α) with
            | .ok v => next := next.push v
            | .error err => throw s!"invalid filter value for `{column}`: {err}"
          .ok (true, next)
      | .any, _ =>
        .error s!"`any` filter on `{column}` needs a list"
      | _, _ =>
        .error s!"filter on `{column}` must use `eq` or `any`"

/-- Extract `eq` and `any` filter values for `column` from the top-level `AND` part of `filters`.
Returns `none` if `column` is not constrained; returns `.error` if `column` appears under `or`,
uses an operator other than `eq`/`any`, has an empty list, or fails JSON decoding. -/
public def RawFilter.extractColumnValues (α : Type) [Lean.FromJson α]
    (filters : List RawFilter) (column : String) : Except String (Option (Array α)) := do
  let (found, values) ← filters.foldlM
    (fun st f => collectColumnValues α column false f st)
    (false, #[])
  if !found then
    .ok none
  else if values.isEmpty then
    .error s!"filter on `{column}` has no value"
  else
    .ok (some values)

/-- Extract `eq` and `any` filter values for `column` from the top-level `AND` part of `q`.
Returns `none` if `column` is not constrained; returns `.error` if `column` appears under `or`,
uses an operator other than `eq`/`any`, has an empty list, or fails JSON decoding. -/
public def Query.filterValues {M : Type} (α : Type) [Lean.FromJson α]
    (q : Query M) (column : String) : Except String (Option (Array α)) :=
  RawFilter.extractColumnValues α q.raw.filters column

/-- Maps a column's value type `α` to the argument type accepted by `contains`. -/
public class ContainsArg (α : Type) (Arg : outParam Type) where

public instance : ContainsArg String String where
public instance {β : Type} : ContainsArg (List β) β where
public instance {β : Type} : ContainsArg (Array β) β where

/-- Extracts the element type `Elem` of a PostgreSQL array-backed Lean collection. -/
public class ArrayElem (α : Type) (Elem : outParam Type) where

public instance {β : Type} : ArrayElem (List β) β where
public instance {β : Type} : ArrayElem (Array β) β where

/-- Typed column handle carrying the model `M`, scalar value type `α`,
compile-time allowed operators `ops`, and `orderable` flag. -/
public structure ColRef (M : Type) (α : Type) (ops : List QueryOp) (orderable : Bool) where
  fieldName : String
  elemSqlType : Option SqlTypeKind := none

namespace ColRef

private def scalarLeaf {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (op : QueryOp) (v : α) : Filter M :=
  { raw := .leaf c.fieldName op (.scalar (Lean.toJson v) (toSqlValue v)) }

private def listLeaf {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α] [SqlType α]
    (c : ColRef M α ops ord) (op : QueryOp) (vs : List α) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName op (.list js ss (some (SqlType.sqlType α))) }

public def eq {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .eq = true := by decide) : Filter M :=
  c.scalarLeaf .eq v

public def neq {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .neq = true := by decide) : Filter M :=
  c.scalarLeaf .neq v

public def gt {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .gt = true := by decide) : Filter M :=
  c.scalarLeaf .gt v

public def gte {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .gte = true := by decide) : Filter M :=
  c.scalarLeaf .gte v

public def lt {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .lt = true := by decide) : Filter M :=
  c.scalarLeaf .lt v

public def lte {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (v : α) (_h : ops.contains .lte = true := by decide) : Filter M :=
  c.scalarLeaf .lte v

public def between {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (lo hi : α) (_h : ops.contains .between = true := by decide) : Filter M :=
  { raw := .leaf c.fieldName .between
      (.range (Lean.toJson lo) (Lean.toJson hi) (toSqlValue lo) (toSqlValue hi)) }

public def any {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α] [SqlType α]
    (c : ColRef M α ops ord) (vs : List α) (_h : ops.contains .any = true := by decide) : Filter M :=
  c.listLeaf .any vs

public def notAny {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α] [SqlType α]
    (c : ColRef M α ops ord) (vs : List α) (_h : ops.contains .notAny = true := by decide) : Filter M :=
  c.listLeaf .notAny vs

public def isNull {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ops.contains .isNull = true := by decide) : Filter M :=
  { raw := .leaf c.fieldName .isNull (.isNull true) }

public def isNotNull {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ops.contains .isNull = true := by decide) : Filter M :=
  { raw := .leaf c.fieldName .isNull (.isNull false) }

public def startsWith {M : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M String ops ord) (prefixStr : String)
    (_h : ops.contains .startsWith = true := by decide) : Filter M :=
  c.scalarLeaf .startsWith prefixStr

public def endsWith {M : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M String ops ord) (suffixStr : String)
    (_h : ops.contains .endsWith = true := by decide) : Filter M :=
  c.scalarLeaf .endsWith suffixStr

public def like {M : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M String ops ord) (pattern : String)
    (_h : ops.contains .like = true := by decide) : Filter M :=
  c.scalarLeaf .like pattern

public def iLike {M : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M String ops ord) (pattern : String)
    (_h : ops.contains .iLike = true := by decide) : Filter M :=
  c.scalarLeaf .iLike pattern

public def contains {M α Arg : Type} {ops : List QueryOp} {ord : Bool}
    [ContainsArg α Arg] [Lean.ToJson Arg] [ToSqlValue Arg]
    (c : ColRef M α ops ord) (v : Arg)
    (_h : ops.contains .contains = true := by decide) : Filter M :=
  { raw := .leaf c.fieldName .contains (.scalar (Lean.toJson v) (toSqlValue v)) }

public def overlaps {M α Elem : Type} {ops : List QueryOp} {ord : Bool}
    [ArrayElem α Elem] [Lean.ToJson Elem] [ToSqlValue Elem] [SqlType Elem]
    (c : ColRef M α ops ord) (vs : List Elem)
    (_h : ops.contains .overlaps = true := by decide) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName .overlaps (.list js ss (some (SqlType.sqlType Elem))) }

public def containsAll {M α Elem : Type} {ops : List QueryOp} {ord : Bool}
    [ArrayElem α Elem] [Lean.ToJson Elem] [ToSqlValue Elem] [SqlType Elem]
    (c : ColRef M α ops ord) (vs : List Elem)
    (_h : ops.contains .containsAll = true := by decide) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName .containsAll (.list js ss (some (SqlType.sqlType Elem))) }

public def asc {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ord = true := by decide) : OrderTerm M :=
  { raw := { field := c.fieldName, dir := .asc } }

public def desc {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ord = true := by decide) : OrderTerm M :=
  { raw := { field := c.fieldName, dir := .desc } }

end ColRef

end AppFrame.Repository.Queryable
