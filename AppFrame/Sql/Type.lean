module

public import Std.Time
public import Lean.Data.Json

namespace AppFrame.Sql

/-- Logical column type describing the Lean value independently of physical database storage. -/
public inductive SqlTypeKind where
  | int16
  | int32
  | int64
  | float32
  | float64
  | money
  | decimal (precision : Option Nat := none) (scale : Option Int := none)
  | text
  | bytea
  | plainDateTime
  | timestamp
  | plainDate
  | plainTime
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
  | array (elem : SqlTypeKind)
  deriving Repr, BEq, DecidableEq

namespace SqlTypeKind

public def isArray : SqlTypeKind → Bool
  | .array _ => true
  | _ => false

public def isJson : SqlTypeKind → Bool
  | .json | .jsonb => true
  | _ => false

public def isInteger : SqlTypeKind → Bool
  | .int16 | .int32 | .int64 => true
  | _ => false

public def isInstant : SqlTypeKind → Bool
  | .timestamp => true
  | _ => false

public def kindName : SqlTypeKind → String
  | .int16 => "int16"
  | .int32 => "int32"
  | .int64 => "int64"
  | .float32 => "float32"
  | .float64 => "float64"
  | .money => "money"
  | .decimal (some p) (some s) => s!"decimal({p}, {s})"
  | .decimal (some p) none => s!"decimal({p})"
  | .decimal none _ => "decimal"
  | .text => "text"
  | .bytea => "bytea"
  | .plainDateTime => "plainDateTime"
  | .timestamp => "timestamp"
  | .plainDate => "plainDate"
  | .plainTime => "plainTime"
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
  | .pgLsn => "pgLsn"
  | .pgSnapshot => "pgSnapshot"
  | .array elem => s!"array({elem.kindName})"

public instance : ToString SqlTypeKind where
  toString := kindName

end SqlTypeKind

/-- Typeclass mapping a Lean type to its logical `SqlTypeKind` and nullability. -/
public class SqlType (α : Type) where
  sqlType : SqlTypeKind
  nullable : Bool := false

public instance [SqlType α] : SqlType (Option α) where
  sqlType := SqlType.sqlType α
  nullable := true

public instance : SqlType String where sqlType := .text
public instance : SqlType Bool where sqlType := .boolean
public instance : SqlType Float where sqlType := .float64
public instance : SqlType Float32 where sqlType := .float32
public instance : SqlType Int16 where sqlType := .int16
public instance : SqlType Int32 where sqlType := .int32
public instance : SqlType Int64 where sqlType := .int64
public instance : SqlType ByteArray where sqlType := .bytea
public instance : SqlType Std.Time.Timestamp where sqlType := .timestamp
public instance : SqlType Std.Time.PlainDateTime where sqlType := .plainDateTime
public instance : SqlType Std.Time.PlainDate where sqlType := .plainDate
public instance : SqlType Std.Time.PlainTime where sqlType := .plainTime
public instance : SqlType Lean.Json where sqlType := .jsonb

public instance [SqlType α] : SqlType (List α) where
  sqlType := .array (SqlType.sqlType α)

public instance [SqlType α] : SqlType (Array α) where
  sqlType := .array (SqlType.sqlType α)

public instance (priority := low) {α : Type} : SqlType (List α) where sqlType := .jsonb
public instance (priority := low) {α : Type} : SqlType (Array α) where sqlType := .jsonb

end AppFrame.Sql
