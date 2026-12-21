module

public import Lean.Data.Json
public import AppFrame.Repository.Plan
public import AppFrame.Sql
public import AppFrame.Relations
public import AppFrame.Schema.Core
public import AppFrame.Repository.Present

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (BackendSql SqlRow SqlType SqlTypeKind SqlValue ToSqlValue TableSchema toSqlValue)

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
  | list (json : Array Lean.Json) (sql : Array SqlValue) (elemType : Option SqlTypeKind := none)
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
  sqlType : SqlTypeKind
  nullable : Bool
  primaryKey : Bool
  isWriteGuard : Bool
  orderable : Bool
  allowedOps : List QueryOp
  scalarSchema : AppFrame.Schema.SchemaExpr := .unknown
  elemSchema : Option AppFrame.Schema.SchemaExpr := none
  decodeJson : Lean.Json → Except String SqlValue
  decodeJsonElem : Option (Lean.Json → Except String SqlValue) := none
  decodeSqlToJson : SqlValue → Except String Lean.Json

/-- The SQL `FROM` source of a `Queryable` model: either a logical table
or an inline SQL subquery (`@[db_subquery (reads := [Invoice], postgres := "...", ...)]`). -/
public inductive QuerySource where
  | table (schema : TableSchema) (tiebreakerOverride : Option (List String) := none)
  | subquery (name : String) (sql : BackendSql) (reads : List TableSchema) (tiebreaker : List String := [])
  deriving Repr, BEq

namespace QuerySource

public def name : QuerySource → String
  | .table s _ => s.name
  | .subquery n _ _ _ => n

public def tiebreaker : QuerySource → List String
  | .table s none => s.primaryKey
  | .table _ (some tb) => tb
  | .subquery _ _ _ tb => tb

end QuerySource

open AppFrame.Sql (PlanError)
open AppFrame.Repository (Statement ChildTemplate)

/-- Backend callback compiling a root `SELECT` statement. -/
public abbrev SelectPlanner :=
  QuerySource → List ColMeta → RawQuery → List String → QueryLimits →
    Except PlanError Statement

/-- Backend callback compiling a split-query child `SELECT` template. -/
public abbrev ChildPlanner :=
  List String → QuerySource → List ColMeta → List (String × String) →
    RawQuery → Bool → List String → QueryLimits →
    Except PlanError ChildTemplate

end AppFrame.Repository.Queryable
