module

public import Std.Time
public import Lean.Data.Json
public import AppFrame.Sql.Target
public import AppFrame.Sql.Value

namespace AppFrame.Sql

/-- Physical column storage metadata for a single database backend. -/
public structure ColumnStorage where
  ddlType : String
  checkClause? : String → Option String := fun _ => none
  emptyCollectionDefault? : Option String := none
  isArray : Bool := false
  arrayElemDdlType? : Option String := none
  isJson : Bool := false
  orderable : Bool := true
  unsupportedOp? : String → Option String := fun _ => none
  jsonElemDecode? : Option (Lean.Json → Except String SqlValue) := none

public instance : BEq ColumnStorage where
  beq a b :=
    a.ddlType == b.ddlType &&
    a.emptyCollectionDefault? == b.emptyCollectionDefault? &&
    a.isArray == b.isArray &&
    a.arrayElemDdlType? == b.arrayElemDdlType? &&
    a.isJson == b.isJson &&
    a.orderable == b.orderable

public instance : Repr ColumnStorage where
  reprPrec s _ :=
    f!"ColumnStorage(ddlType := {repr s.ddlType}, isArray := {repr s.isArray}, isJson := {repr s.isJson}, orderable := {repr s.orderable})"

public instance : BEq (Except String ColumnStorage) where
  beq
    | .ok a, .ok b => a == b
    | .error a, .error b => a == b
    | _, _ => false

/-- Backend-agnostic column metadata used by compile-time deriving handlers
(`deriving DbTable` and `deriving DbQueryable`) to validate defaults and operators
without depending on any concrete dialect. -/
public class ColumnMeta (α : Type) where
  nullable : Bool := false
  supportsTextLiteral : Bool := false
  intLiteralBounds? : Option (Int × Int) := none
  supportsBoolLiteral : Bool := false
  supportsNowDefault : Bool := false
  supportsUuidV7Default : Bool := false
  isText : Bool := false
  isArray : Bool := false
  isComparable : Bool := false

public instance [ColumnMeta α] : ColumnMeta (Option α) where
  nullable := true
  supportsTextLiteral := ColumnMeta.supportsTextLiteral (α := α)
  intLiteralBounds? := ColumnMeta.intLiteralBounds? (α := α)
  supportsBoolLiteral := ColumnMeta.supportsBoolLiteral (α := α)
  supportsNowDefault := ColumnMeta.supportsNowDefault (α := α)
  supportsUuidV7Default := ColumnMeta.supportsUuidV7Default (α := α)
  isText := ColumnMeta.isText (α := α)
  isArray := ColumnMeta.isArray (α := α)
  isComparable := ColumnMeta.isComparable (α := α)

public instance : ColumnMeta String where
  supportsTextLiteral := true
  isText := true
  isComparable := true

public instance : ColumnMeta Bool where
  supportsBoolLiteral := true

public instance : ColumnMeta Float where
  isComparable := true

public instance : ColumnMeta Float32 where
  isComparable := true

public instance : ColumnMeta Int16 where
  intLiteralBounds? := some (-32768, 32767)
  isComparable := true

public instance : ColumnMeta Int32 where
  intLiteralBounds? := some (-2147483648, 2147483647)
  isComparable := true

public instance : ColumnMeta Int64 where
  intLiteralBounds? := some (-9223372036854775808, 9223372036854775807)
  isComparable := true

public instance : ColumnMeta ByteArray where

public instance : ColumnMeta Std.Time.Timestamp where
  supportsNowDefault := true
  isComparable := true

public instance : ColumnMeta Std.Time.PlainDateTime where
  isComparable := true

public instance : ColumnMeta Std.Time.PlainDate where
  isComparable := true

public instance : ColumnMeta Std.Time.PlainTime where
  isComparable := true

public instance : ColumnMeta Lean.Json where

public instance [ColumnMeta α] : ColumnMeta (List α) where
  isArray := true

public instance [ColumnMeta α] : ColumnMeta (Array α) where
  isArray := true

public instance (priority := low) {α : Type} : ColumnMeta (List α) where

public instance (priority := low) {α : Type} : ColumnMeta (Array α) where

/-- Backend-indexed typeclass defining how a Lean value type `α` is stored,
encoded, and decoded on database backend `b`. -/
public class SqlColumn (b : Backend) (α : Type) where
  storage : Except String ColumnStorage
  nullable : Bool := false
  encode : α → Except String SqlValue
  decode : SqlValue → Except String α

namespace SqlColumn

public def storageFor (b : Backend) (α : Type) [SqlColumn b α] : Except String ColumnStorage :=
  SqlColumn.storage (b := b) (α := α)

public def nullableOf (b : Backend) (α : Type) [SqlColumn b α] : Bool :=
  SqlColumn.nullable (b := b) (α := α)

public def encodeValue {b : Backend} {α : Type} [SqlColumn b α] (v : α) : Except String SqlValue :=
  SqlColumn.encode (b := b) v

public def decodeValue {b : Backend} {α : Type} [SqlColumn b α] (v : SqlValue) : Except String α :=
  SqlColumn.decode (b := b) v

end SqlColumn

public instance {b : Backend} [SqlColumn b α] : SqlColumn b (Option α) where
  storage :=
    match SqlColumn.storage (b := b) (α := α) with
    | .error err => .error err
    | .ok s =>
      .ok { s with
        checkClause? := fun q =>
          (s.checkClause? q).map fun cond => s!"({q} IS NULL OR ({cond}))"
      }
  nullable := true
  encode
    | none => .ok .null
    | some v => SqlColumn.encode (b := b) v
  decode
    | .null => .ok none
    | v => some <$> SqlColumn.decode (b := b) v

/-- Decode a named column using `SqlColumn b α`. -/
public def SqlRow.get (b : Backend) [SqlColumn b α] (row : SqlRow) (col : String) :
    Except String α := do
  let some val := row.getRaw? col
    | .error s!"missing column '{col}'"
  match SqlColumn.decode (b := b) val with
  | .ok v => .ok v
  | .error err => .error s!"column '{col}': {err}"

/-- Decode a column by 0-based index using `SqlColumn b α`. -/
public def SqlRow.getAt (b : Backend) [SqlColumn b α] (row : SqlRow) (idx : Nat) :
    Except String α := do
  let some (col, val) := row.columns[idx]?
    | .error s!"column index {idx} out of bounds (row has {row.columns.size} columns)"
  match SqlColumn.decode (b := b) val with
  | .ok v => .ok v
  | .error err => .error s!"column '{col}' (index {idx}): {err}"

end AppFrame.Sql
