module

public import Std.Time
public import Lean.Data.Json

namespace AppFrame.Postgres

/-- Base PostgreSQL column types. -/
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

/-- Typeclass mapping a Lean type to its PostgreSQL column type and nullability. -/
public class PgType (α : Type) where
  pgType : PgTypeKind
  nullable : Bool := false

public instance [PgType α] : PgType (Option α) where
  pgType := PgType.pgType α
  nullable := true

/-- Marker typeclass identifying a tenant key type (e.g. `TenantId`). -/
public class PgTenantKey (α : Type) : Prop

public instance : PgType String where pgType := .text
public instance : PgType Bool where pgType := .boolean
public instance : PgType Float where pgType := .float8
public instance : PgType Float32 where pgType := .float4
public instance : PgType Int16 where pgType := .int2
public instance : PgType Int32 where pgType := .int4
public instance : PgType Int64 where pgType := .int8
public instance : PgType ByteArray where pgType := .bytea
public instance : PgType Std.Time.Timestamp where pgType := .timestamptz
public instance : PgType Std.Time.PlainDateTime where pgType := .timestamp
public instance : PgType Std.Time.PlainDate where pgType := .date
public instance : PgType Std.Time.PlainTime where pgType := .time
public instance : PgType Lean.Json where pgType := .jsonb
public instance [PgType α] : PgType (List α) where
  pgType := .array (PgType.pgType α)

public instance [PgType α] : PgType (Array α) where
  pgType := .array (PgType.pgType α)

public instance (priority := low) {α : Type} : PgType (List α) where pgType := .jsonb
public instance (priority := low) {α : Type} : PgType (Array α) where pgType := .jsonb

end AppFrame.Postgres
