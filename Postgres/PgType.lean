namespace Postgres

/-- Base PostgreSQL column types. -/
inductive PgTypeKind where
  | int2
  | int4
  | int8
  | float4
  | float8
  | money
  | decimal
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
  deriving Repr, BEq, DecidableEq

namespace PgTypeKind

def toSql : PgTypeKind → String
  | .int2 => "int2"
  | .int4 => "int4"
  | .int8 => "int8"
  | .float4 => "float4"
  | .float8 => "float8"
  | .money => "money"
  | .decimal => "decimal"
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

instance : ToString PgTypeKind where
  toString := toSql

end PgTypeKind

/-- Typeclass mapping a Lean type to its PostgreSQL column type and nullability. -/
class PgType (α : Type) where
  pgType : PgTypeKind
  nullable : Bool := false

instance [PgType α] : PgType (Option α) where
  pgType := PgType.pgType α
  nullable := true

/-- Marker typeclass identifying a tenant key type (e.g. `TenantId`). -/
class PgTenantKey (α : Type) : Prop

end Postgres
