module

public import AppFrame.Sql
public import AppFrame.Postgres.Target

namespace AppFrame.Postgres

open AppFrame.Sql

/-- Physical PostgreSQL column type. -/
public inductive PgTypeKind where
  | int2
  | int4
  | int8
  | float4
  | float8
  | money
  | numeric (precision : Option Nat := none) (scale : Option Int := none)
  | text
  | bytea
  | timestamp
  | timestamptz
  | date
  | time
  | timetz
  | interval
  | boolean
  | uuid
  | jsonb
  | json
  | inet
  | cidr
  | macaddr
  | macaddr8
  | tsvector
  | tsquery
  | xml
  | point
  | line
  | lseg
  | box
  | path
  | polygon
  | circle
  | pgLsn
  | pgSnapshot
  | array (elem : PgTypeKind)
  deriving Repr, BEq, DecidableEq

namespace PgTypeKind

public def toSql : PgTypeKind → String
  | .int2 => "int2"
  | .int4 => "int4"
  | .int8 => "int8"
  | .float4 => "float4"
  | .float8 => "float8"
  | .money => "money"
  | .numeric (some precision) (some scale) => s!"numeric({precision}, {scale})"
  | .numeric (some precision) none => s!"numeric({precision})"
  | .numeric none _ => "numeric"
  | .text => "text"
  | .bytea => "bytea"
  | .timestamp => "timestamp"
  | .timestamptz => "timestamptz"
  | .date => "date"
  | .time => "time"
  | .timetz => "timetz"
  | .interval => "interval"
  | .boolean => "boolean"
  | .uuid => "uuid"
  | .jsonb => "jsonb"
  | .json => "json"
  | .inet => "inet"
  | .cidr => "cidr"
  | .macaddr => "macaddr"
  | .macaddr8 => "macaddr8"
  | .tsvector => "tsvector"
  | .tsquery => "tsquery"
  | .xml => "xml"
  | .point => "point"
  | .line => "line"
  | .lseg => "lseg"
  | .box => "box"
  | .path => "path"
  | .polygon => "polygon"
  | .circle => "circle"
  | .pgLsn => "pg_lsn"
  | .pgSnapshot => "pg_snapshot"
  | .array elem => s!"{elem.toSql}[]"

public instance : ToString PgTypeKind where
  toString := toSql

end PgTypeKind

/-- Map a logical `SqlTypeKind` to its physical PostgreSQL `PgTypeKind`. -/
public def toPgTypeKind : SqlTypeKind → PgTypeKind
  | .int16 => .int2
  | .int32 => .int4
  | .int64 => .int8
  | .float32 => .float4
  | .float64 => .float8
  | .money => .money
  | .decimal p s => .numeric p s
  | .text => .text
  | .bytea => .bytea
  | .plainDateTime => .timestamp
  | .timestamp => .timestamptz
  | .plainDate => .date
  | .plainTime => .time
  | .timetz => .timetz
  | .interval => .interval
  | .boolean => .boolean
  | .uuid => .uuid
  | .jsonb => .jsonb
  | .json => .json
  | .inet => .inet
  | .cidr => .cidr
  | .macaddr => .macaddr
  | .macaddr8 => .macaddr8
  | .tsvector => .tsvector
  | .tsquery => .tsquery
  | .xml => .xml
  | .point => .point
  | .line => .line
  | .lseg => .lseg
  | .box => .box
  | .path => .path
  | .polygon => .polygon
  | .circle => .circle
  | .pgLsn => .pgLsn
  | .pgSnapshot => .pgSnapshot
  | .array elem => .array (toPgTypeKind elem)

/-- Quote a PostgreSQL identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

/-- Quote a PostgreSQL table reference; unqualified tables omit `"public".` in DML. -/
public def quoteDmlTable (table : TableSchema) : String :=
  match table.schemaName with
  | none => quoteIdent table.name
  | some s =>
    if s == "public" || s.isEmpty then
      quoteIdent table.name
    else
      s!"{quoteIdent s}.{quoteIdent table.name}"

/-- Quote a PostgreSQL table reference for DDL (defaulting unqualified tables to `"public"`). -/
public def quoteDdlTable (schemaName : Option String) (tableName : String) : String :=
  let ns := match schemaName with
    | some s => if s.isEmpty then "public" else s
    | none => "public"
  s!"{quoteIdent ns}.{quoteIdent tableName}"

private def quotePgArrayElem (s : String) : String :=
  let escaped := s.replace "\\" "\\\\" |>.replace "\"" "\\\""
  "\"" ++ escaped ++ "\""

private def byteaToHex (v : ByteArray) : String :=
  v.toList.foldl (init := "\\x") fun acc b =>
    let hi := Nat.digitChar (b.toNat >>> 4)
    let lo := Nat.digitChar (b.toNat &&& 0xf)
    acc.push hi |>.push lo

/-- Format a `SqlValue` as an element inside a PostgreSQL array text literal (`{...}`). -/
public partial def toPgArrayElem : SqlValue → String
  | .null => "NULL"
  | .bool v => if v then "true" else "false"
  | .int16 v => toString v
  | .int32 v => toString v
  | .int64 v => toString v
  | .float32 v => toString v
  | .float64 v => toString v
  | .text v => quotePgArrayElem v
  | .bytea v => byteaToHex v |> quotePgArrayElem
  | .uuid v => quotePgArrayElem v
  | .timestamptz v => quotePgArrayElem v
  | .timestamp v => quotePgArrayElem v
  | .date v => quotePgArrayElem v
  | .time v => quotePgArrayElem v
  | .decimal v => quotePgArrayElem v
  | .interval m d u => quotePgArrayElem s!"{m} mons {d} days {u} us"
  | .json v => v.compress |> quotePgArrayElem
  | .jsonb v => v.compress |> quotePgArrayElem
  | .array vs _ => "{" ++ (vs.toList.map toPgArrayElem |> ",".intercalate) ++ "}"

/-- Format an array of `SqlValue`s as a PostgreSQL array text literal (`{elem1,elem2,...}`),
suitable for binding as a `text[]` element in `unnest(...)` and casting back to `T[]`. -/
public def toPgArrayLiteral (vs : Array SqlValue) : String :=
  "{" ++ (vs.toList.map toPgArrayElem |> ",".intercalate) ++ "}"

end AppFrame.Postgres
