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
  | decimal (precision : Option Nat := none) (scale : Option Int := none)
  | text
  | bytes
  | plainDateTime
  | timestamp
  | plainDate
  | plainTime
  | boolean
  | uuid
  | json
  | array (elem : SqlTypeKind)
  deriving Repr, BEq, DecidableEq

namespace SqlTypeKind

public def isArray : SqlTypeKind → Bool
  | .array _ => true
  | _ => false

public def isJson : SqlTypeKind → Bool
  | .json => true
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
  | .decimal (some p) (some s) => s!"decimal({p}, {s})"
  | .decimal (some p) none => s!"decimal({p})"
  | .decimal none _ => "decimal"
  | .text => "text"
  | .bytes => "bytes"
  | .plainDateTime => "plainDateTime"
  | .timestamp => "timestamp"
  | .plainDate => "plainDate"
  | .plainTime => "plainTime"
  | .boolean => "boolean"
  | .uuid => "uuid"
  | .json => "json"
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
public instance : SqlType ByteArray where sqlType := .bytes
public instance : SqlType Std.Time.Timestamp where sqlType := .timestamp
public instance : SqlType Std.Time.PlainDateTime where sqlType := .plainDateTime
public instance : SqlType Std.Time.PlainDate where sqlType := .plainDate
public instance : SqlType Std.Time.PlainTime where sqlType := .plainTime
public instance : SqlType Lean.Json where sqlType := .json

public instance [SqlType α] : SqlType (List α) where
  sqlType := .array (SqlType.sqlType α)

public instance [SqlType α] : SqlType (Array α) where
  sqlType := .array (SqlType.sqlType α)

public instance (priority := low) {α : Type} : SqlType (List α) where sqlType := .json
public instance (priority := low) {α : Type} : SqlType (Array α) where sqlType := .json

end AppFrame.Sql
