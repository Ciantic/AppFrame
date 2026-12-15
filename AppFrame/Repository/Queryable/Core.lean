module

public import Lean.Data.Json
public import AppFrame.Postgres
public import AppFrame.Relations
public import AppFrame.Schema.Core
public import AppFrame.Repository.Present

namespace AppFrame.Repository.Queryable

open AppFrame.Postgres (PgType PgTypeKind SqlRow SqlValue ToSqlValue TableSchema toSqlValue)

/-- Filter operators supported in both Lean query builders and the JSON wire format. -/
public inductive QueryOp where
  | eq
  | neq
  | any
  | notAny
  | gt
  | gte
  | lt
  | lte
  | between
  | contains
  | startsWith
  | endsWith
  | like
  | iLike
  | isNull
  | overlaps
  | containsAll
  deriving Repr, DecidableEq

@[expose]
public def QueryOp.beq : QueryOp → QueryOp → Bool
  | .eq, .eq | .neq, .neq | .any, .any | .notAny, .notAny
  | .gt, .gt | .gte, .gte | .lt, .lt | .lte, .lte | .between, .between
  | .contains, .contains | .startsWith, .startsWith | .endsWith, .endsWith
  | .like, .like | .iLike, .iLike | .isNull, .isNull
  | .overlaps, .overlaps | .containsAll, .containsAll => true
  | _, _ => false

public instance : BEq QueryOp where
  beq := QueryOp.beq

namespace QueryOp

/-- Wire-format `camelCase` operator suffix. -/
public def toWireName : QueryOp → String
  | .eq => "eq"
  | .neq => "neq"
  | .any => "any"
  | .notAny => "notAny"
  | .gt => "gt"
  | .gte => "gte"
  | .lt => "lt"
  | .lte => "lte"
  | .between => "between"
  | .contains => "contains"
  | .startsWith => "startsWith"
  | .endsWith => "endsWith"
  | .like => "like"
  | .iLike => "iLike"
  | .isNull => "isNull"
  | .overlaps => "overlaps"
  | .containsAll => "containsAll"

/-- Parse a wire-format `camelCase` operator suffix. -/
public def fromWireName? : String → Option QueryOp
  | "eq" => some .eq
  | "neq" => some .neq
  | "any" => some .any
  | "notAny" => some .notAny
  | "gt" => some .gt
  | "gte" => some .gte
  | "lt" => some .lt
  | "lte" => some .lte
  | "between" => some .between
  | "contains" => some .contains
  | "startsWith" => some .startsWith
  | "endsWith" => some .endsWith
  | "like" => some .like
  | "iLike" => some .iLike
  | "isNull" => some .isNull
  | "overlaps" => some .overlaps
  | "containsAll" => some .containsAll
  | _ => none

public instance : ToString QueryOp where
  toString := toWireName

end QueryOp

/-- Sort direction for `ORDER BY` terms. -/
public inductive OrderDir where
  | asc
  | desc
  deriving Repr, BEq, DecidableEq

namespace OrderDir

public def toSql : OrderDir → String
  | .asc => "ASC"
  | .desc => "DESC"

public def toWire : OrderDir → String
  | .asc => "asc"
  | .desc => "desc"

public def fromWire? : String → Option OrderDir
  | "asc" => some .asc
  | "desc" => some .desc
  | _ => none

public instance : ToString OrderDir where
  toString := toWire

end OrderDir

/-- Safety bounds applied to parsed and rendered queries. -/
public structure QueryLimits where
  defaultLimit : Nat := 50
  maxLimit : Nat := 200
  maxFilterDepth : Nat := 16
  maxFilterNodes : Nat := 128
  maxIncludeDepth : Nat := 3
  deriving Repr, BEq

/-- Filter leaf value carrying both canonical JSON and typed `SqlValue` representation. -/
public inductive FilterValue where
  | scalar (json : Lean.Json) (sql : SqlValue)
  | list (json : Array Lean.Json) (sql : Array SqlValue) (elemType : Option PgTypeKind := none)
  | range (loJson hiJson : Lean.Json) (loSql hiSql : SqlValue)
  | isNull (flag : Bool)

public def beqJsonArray (a b : Array Lean.Json) : Bool :=
  a.size == b.size && (Array.zip a b |>.all fun (x, y) => x == y)

public def beqSqlArray (a b : Array SqlValue) : Bool :=
  a.size == b.size && (Array.zip a b |>.all fun (x, y) => x == y)

public instance : BEq FilterValue where
  beq
    | .scalar j1 s1, .scalar j2 s2 => j1 == j2 && s1 == s2
    | .list j1 s1 e1, .list j2 s2 e2 => beqJsonArray j1 j2 && beqSqlArray s1 s2 && e1 == e2
    | .range lj1 hj1 ls1 hs1, .range lj2 hj2 ls2 hs2 =>
      lj1 == lj2 && hj1 == hj2 && ls1 == ls2 && hs1 == hs2
    | .isNull f1, .isNull f2 => f1 == f2
    | _, _ => false

public instance : Repr FilterValue where
  reprPrec v prec :=
    match v with
    | .scalar j s => Repr.addAppParen (f!"FilterValue.scalar {repr j.compress} {repr s}") prec
    | .list js ss e =>
      let jStrs := js.map Lean.Json.compress
      Repr.addAppParen (f!"FilterValue.list {repr jStrs} {repr ss} {repr e}") prec
    | .range lj hj ls hs =>
      Repr.addAppParen (f!"FilterValue.range {repr lj.compress} {repr hj.compress} {repr ls} {repr hs}") prec
    | .isNull b => Repr.addAppParen (f!"FilterValue.isNull {repr b}") prec

/-- Untyped filter AST shared by the typed Lean builder and the JSON wire parser. -/
public inductive RawFilter where
  | leaf (field : String) (op : QueryOp) (value : FilterValue)
  | and (children : List RawFilter)
  | or (children : List RawFilter)

public partial def beqRawFilter : RawFilter → RawFilter → Bool
  | .leaf f1 o1 v1, .leaf f2 o2 v2 => f1 == f2 && o1 == o2 && v1 == v2
  | .and xs, .and ys => xs.length == ys.length && (List.zip xs ys |>.all fun (x, y) => beqRawFilter x y)
  | .or xs, .or ys => xs.length == ys.length && (List.zip xs ys |>.all fun (x, y) => beqRawFilter x y)
  | _, _ => false

public instance : BEq RawFilter where
  beq := beqRawFilter

public partial def reprRawFilter : RawFilter → Std.Format
  | .leaf f o v => f!"RawFilter.leaf {repr f} {repr o} {repr v}"
  | .and xs =>
    let parts := xs.map reprRawFilter
    f!"RawFilter.and [{Std.Format.joinSep parts ", "}]"
  | .or xs =>
    let parts := xs.map reprRawFilter
    f!"RawFilter.or [{Std.Format.joinSep parts ", "}]"

public instance : Repr RawFilter where
  reprPrec f prec := Repr.addAppParen (reprRawFilter f) prec

/-- Untyped `ORDER BY` term. -/
public structure RawOrderTerm where
  field : String
  dir : OrderDir := .asc
  deriving Repr, BEq

mutual
  /-- Untyped include specification for either a reference (`.one`/`.optionalOne`)
  or a collection (`.many`) relation. -/
  public inductive RawInclude where
    | ref (select : Option (List String)) (includes : List (String × RawInclude))
    | many (query : RawQuery)

  /-- Untyped query AST shared by the typed Lean builder and the JSON wire parser. -/
  public inductive RawQuery where
    | mk
      (select : Option (List String))
      (includes : List (String × RawInclude))
      (filters : List RawFilter)
      (orderBy : List RawOrderTerm)
      (limit : Option Nat)
      (offset : Option Nat)
end

namespace RawQuery

public def select : RawQuery → Option (List String)
  | .mk s _ _ _ _ _ => s

public def includes : RawQuery → List (String × RawInclude)
  | .mk _ i _ _ _ _ => i

public def filters : RawQuery → List RawFilter
  | .mk _ _ f _ _ _ => f

public def orderBy : RawQuery → List RawOrderTerm
  | .mk _ _ _ o _ _ => o

public def limit : RawQuery → Option Nat
  | .mk _ _ _ _ l _ => l

public def offset : RawQuery → Option Nat
  | .mk _ _ _ _ _ off => off

public def withSelect (q : RawQuery) (s : Option (List String)) : RawQuery :=
  .mk s q.includes q.filters q.orderBy q.limit q.offset

public def withIncludes (q : RawQuery) (inc : List (String × RawInclude)) : RawQuery :=
  .mk q.select inc q.filters q.orderBy q.limit q.offset

public def withFilters (q : RawQuery) (fs : List RawFilter) : RawQuery :=
  .mk q.select q.includes fs q.orderBy q.limit q.offset

public def withOrderBy (q : RawQuery) (os : List RawOrderTerm) : RawQuery :=
  .mk q.select q.includes q.filters os q.limit q.offset

public def withLimit (q : RawQuery) (l : Option Nat) : RawQuery :=
  .mk q.select q.includes q.filters q.orderBy l q.offset

public def withOffset (q : RawQuery) (off : Option Nat) : RawQuery :=
  .mk q.select q.includes q.filters q.orderBy q.limit off

end RawQuery

public instance : Inhabited RawQuery where
  default := .mk none [] [] [] none none

mutual
  public partial def beqRawInclude : RawInclude → RawInclude → Bool
    | .ref s1 i1, .ref s2 i2 => s1 == s2 && beqIncludeList i1 i2
    | .many q1, .many q2 => beqRawQuery q1 q2
    | _, _ => false

  public partial def beqIncludeList : List (String × RawInclude) → List (String × RawInclude) → Bool
    | [], [] => true
    | (k1, v1) :: xs, (k2, v2) :: ys => k1 == k2 && beqRawInclude v1 v2 && beqIncludeList xs ys
    | _, _ => false

  public partial def beqRawQuery : RawQuery → RawQuery → Bool
    | .mk s1 i1 f1 o1 l1 off1, .mk s2 i2 f2 o2 l2 off2 =>
      s1 == s2 && beqIncludeList i1 i2 && f1 == f2 && o1 == o2 && l1 == l2 && off1 == off2
end

public instance : BEq RawInclude where
  beq := beqRawInclude

public instance : BEq RawQuery where
  beq := beqRawQuery

mutual
  public partial def reprRawInclude : RawInclude → Std.Format
    | .ref s inc =>
      let incFmts := inc.map fun (k, v) => f!"({repr k}, {reprRawInclude v})"
      f!"RawInclude.ref {repr s} [{Std.Format.joinSep incFmts ", "}]"
    | .many q => f!"RawInclude.many ({reprRawQuery q})"

  public partial def reprRawQuery : RawQuery → Std.Format
    | .mk s inc fs os l off =>
      let incFmts := inc.map fun (k, v) => f!"({repr k}, {reprRawInclude v})"
      f!"RawQuery.mk (select := {repr s}) (includes := [{Std.Format.joinSep incFmts ", "}]) (filters := {repr fs}) (orderBy := {repr os}) (limit := {repr l}) (offset := {repr off})"
end

public instance : Repr RawInclude where
  reprPrec i prec := Repr.addAppParen (reprRawInclude i) prec

public instance : Repr RawQuery where
  reprPrec q prec := Repr.addAppParen (reprRawQuery q) prec

/-- Per-column metadata used by the JSON codec, SQL renderer, and projection decoder. -/
public structure ColMeta where
  name : String
  pgType : PgTypeKind
  nullable : Bool
  primaryKey : Bool
  isOwnerTenant : Bool
  orderable : Bool
  allowedOps : List QueryOp
  scalarSchema : AppFrame.Schema.SchemaExpr := .unknown
  elemSchema : Option AppFrame.Schema.SchemaExpr := none
  decodeJson : Lean.Json → Except String SqlValue
  decodeJsonElem : Option (Lean.Json → Except String SqlValue) := none
  decodeSqlToJson : SqlValue → Except String Lean.Json

/-- The SQL `FROM` source of a `Queryable` model: either a physical PostgreSQL table
or an inline SQL subquery (`@[db_subquery "..."]`). -/
public inductive QuerySource where
  | table (schema : TableSchema) (tiebreakerOverride : Option (List String) := none)
  | subquery (name : String) (sql : String) (tiebreaker : List String := [])
  deriving Repr, BEq

namespace QuerySource

public def name : QuerySource → String
  | .table s _ => s.name
  | .subquery n _ _ => n

public def tiebreaker : QuerySource → List String
  | .table s none => s.primaryKey
  | .table _ (some tb) => tb
  | .subquery _ _ tb => tb

end QuerySource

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

/-- Whether a `Queryable` model has an owner-tenant column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
public inductive QueryOwnershipScope where
  | global
  | tenant
  deriving Repr, BEq, DecidableEq

/-- Type-level ownership scope of a `Queryable` model, emitted by `deriving DbQueryable`. -/
public class QueryOwnership (M : Type) (scope : outParam QueryOwnershipScope) where

/-- Marker class emitted by `deriving DbQueryable` when a tenant-scoped model's
owner-tenant column allows `eq` or `any` filtering (required for tenant-scoped query routes). -/
public class TenantFilterable (M : Type) where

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
  elemPgType : Option PgTypeKind := none

namespace ColRef

private def scalarLeaf {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α]
    (c : ColRef M α ops ord) (op : QueryOp) (v : α) : Filter M :=
  { raw := .leaf c.fieldName op (.scalar (Lean.toJson v) (toSqlValue v)) }

private def listLeaf {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α] [PgType α]
    (c : ColRef M α ops ord) (op : QueryOp) (vs : List α) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName op (.list js ss (some (PgType.pgType α))) }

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
    [Lean.ToJson α] [ToSqlValue α] [PgType α]
    (c : ColRef M α ops ord) (vs : List α) (_h : ops.contains .any = true := by decide) : Filter M :=
  c.listLeaf .any vs

public def notAny {M α : Type} {ops : List QueryOp} {ord : Bool}
    [Lean.ToJson α] [ToSqlValue α] [PgType α]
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
    [ArrayElem α Elem] [Lean.ToJson Elem] [ToSqlValue Elem] [PgType Elem]
    (c : ColRef M α ops ord) (vs : List Elem)
    (_h : ops.contains .overlaps = true := by decide) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName .overlaps (.list js ss (some (PgType.pgType Elem))) }

public def containsAll {M α Elem : Type} {ops : List QueryOp} {ord : Bool}
    [ArrayElem α Elem] [Lean.ToJson Elem] [ToSqlValue Elem] [PgType Elem]
    (c : ColRef M α ops ord) (vs : List Elem)
    (_h : ops.contains .containsAll = true := by decide) : Filter M :=
  let js := vs.toArray.map Lean.toJson
  let ss := vs.toArray.map toSqlValue
  { raw := .leaf c.fieldName .containsAll (.list js ss (some (PgType.pgType Elem))) }

public def asc {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ord = true := by decide) : OrderTerm M :=
  { raw := { field := c.fieldName, dir := .asc } }

public def desc {M α : Type} {ops : List QueryOp} {ord : Bool}
    (c : ColRef M α ops ord) (_h : ord = true := by decide) : OrderTerm M :=
  { raw := { field := c.fieldName, dir := .desc } }

end ColRef

end AppFrame.Repository.Queryable
