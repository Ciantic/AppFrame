module

public import AppFrame.Sql
public import AppFrame.Postgres.Target

namespace AppFrame.Postgres

open AppFrame.Sql

/-- Map a logical `SqlTypeKind` to its physical PostgreSQL column type SQL name. -/
public def pgTypeSql : SqlTypeKind → String
  | .int16 => "int2"
  | .int32 => "int4"
  | .int64 => "int8"
  | .float32 => "float4"
  | .float64 => "float8"
  | .decimal (some precision) (some scale) => s!"numeric({precision}, {scale})"
  | .decimal (some precision) none => s!"numeric({precision})"
  | .decimal none _ => "numeric"
  | .text => "text"
  | .bytes => "bytea"
  | .plainDateTime => "timestamp"
  | .timestamp => "timestamptz"
  | .plainDate => "date"
  | .plainTime => "time"
  | .boolean => "boolean"
  | .uuid => "uuid"
  | .json => "jsonb"
  | .array elem => s!"{pgTypeSql elem}[]"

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
  | .bytes v => byteaToHex v |> quotePgArrayElem
  | .uuid v => quotePgArrayElem v
  | .timestamp v => quotePgArrayElem v
  | .plainDateTime v => quotePgArrayElem v
  | .plainDate v => quotePgArrayElem v
  | .plainTime v => quotePgArrayElem v
  | .decimal v => quotePgArrayElem v
  | .json v => v.compress |> quotePgArrayElem
  | .array vs _ => "{" ++ (vs.toList.map toPgArrayElem |> ",".intercalate) ++ "}"

/-- Format an array of `SqlValue`s as a PostgreSQL array text literal (`{elem1,elem2,...}`),
suitable for binding as a `text[]` element in `unnest(...)` and casting back to `T[]`. -/
public def toPgArrayLiteral (vs : Array SqlValue) : String :=
  "{" ++ (vs.toList.map toPgArrayElem |> ",".intercalate) ++ "}"

end AppFrame.Postgres
