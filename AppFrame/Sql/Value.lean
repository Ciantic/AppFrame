module

public import Std.Time
public import Lean.Data.Json
public import AppFrame.Sql.Type

namespace AppFrame.Sql

/-- Logical typed SQL value used for both bind parameters and decoded result columns. -/
public inductive SqlValue where
  | null
  | bool (v : Bool)
  | int16 (v : Int16)
  | int32 (v : Int32)
  | int64 (v : Int64)
  | float32 (v : Float32)
  | float64 (v : Float)
  | text (v : String)
  | bytea (v : ByteArray)
  | uuid (v : String)
  | timestamptz (v : String)
  | timestamp (v : String)
  | date (v : String)
  | time (v : String)
  | decimal (v : String)
  | interval (months : Int32) (days : Int32) (microseconds : Int64)
  | json (v : Lean.Json)
  | jsonb (v : Lean.Json)
  | array (v : Array SqlValue) (elemType : Option SqlTypeKind := none)

public partial def sqlValueBeq : SqlValue → SqlValue → Bool
  | .null, .null => true
  | .bool a, .bool b => a == b
  | .int16 a, .int16 b => a == b
  | .int32 a, .int32 b => a == b
  | .int64 a, .int64 b => a == b
  | .float32 a, .float32 b => a == b
  | .float64 a, .float64 b => a == b
  | .text a, .text b => a == b
  | .bytea a, .bytea b => a == b
  | .uuid a, .uuid b => a == b
  | .timestamptz a, .timestamptz b => a == b
  | .timestamp a, .timestamp b => a == b
  | .date a, .date b => a == b
  | .time a, .time b => a == b
  | .decimal a, .decimal b => a == b
  | .interval m1 d1 u1, .interval m2 d2 u2 => m1 == m2 && d1 == d2 && u1 == u2
  | .json a, .json b => a == b
  | .jsonb a, .jsonb b => a == b
  | .array a _, .array b _ =>
    a.size == b.size && (Array.zip a b |>.all fun (x, y) => sqlValueBeq x y)
  | _, _ => false

public instance : BEq SqlValue where
  beq := sqlValueBeq

public partial def sqlValueRepr : SqlValue → Std.Format
  | .null => "SqlValue.null"
  | .bool v => f!"SqlValue.bool {repr v}"
  | .int16 v => f!"SqlValue.int16 {repr v}"
  | .int32 v => f!"SqlValue.int32 {repr v}"
  | .int64 v => f!"SqlValue.int64 {repr v}"
  | .float32 v => f!"SqlValue.float32 {repr v}"
  | .float64 v => f!"SqlValue.float64 {repr v}"
  | .text v => f!"SqlValue.text {repr v}"
  | .bytea v => f!"SqlValue.bytea {repr v.toList}"
  | .uuid v => f!"SqlValue.uuid {repr v}"
  | .timestamptz v => f!"SqlValue.timestamptz {repr v}"
  | .timestamp v => f!"SqlValue.timestamp {repr v}"
  | .date v => f!"SqlValue.date {repr v}"
  | .time v => f!"SqlValue.time {repr v}"
  | .decimal v => f!"SqlValue.decimal {repr v}"
  | .interval m d u => f!"SqlValue.interval {repr m} {repr d} {repr u}"
  | .json v => f!"SqlValue.json {repr v.compress}"
  | .jsonb v => f!"SqlValue.jsonb {repr v.compress}"
  | .array vs _ =>
    let elems := vs.toList.map sqlValueRepr
    f!"SqlValue.array #[{Std.Format.joinSep elems ", "}]"

public instance : Repr SqlValue where
  reprPrec v _ := sqlValueRepr v

namespace SqlValue

/-- Convert a `SqlValue` to `Lean.Json` for generic JSON serialization. -/
public partial def toJson : SqlValue → Lean.Json
  | .null => Lean.Json.null
  | .bool v => Lean.Json.bool v
  | .int16 v => Lean.toJson v.toInt
  | .int32 v => Lean.toJson v.toInt
  | .int64 v => Lean.toJson v.toInt
  | .float32 v => Lean.toJson v.toFloat
  | .float64 v => Lean.toJson v
  | .text v => Lean.Json.str v
  | .bytea v =>
    let hex := v.toList.foldl (init := "\\x") fun acc b =>
      let hi := Nat.digitChar (b.toNat >>> 4)
      let lo := Nat.digitChar (b.toNat &&& 0xf)
      acc.push hi |>.push lo
    Lean.Json.str hex
  | .uuid v => Lean.Json.str v
  | .timestamptz v => Lean.Json.str v
  | .timestamp v => Lean.Json.str v
  | .date v => Lean.Json.str v
  | .time v => Lean.Json.str v
  | .decimal v => Lean.Json.str v
  | .interval m d u =>
    Lean.Json.mkObj [
      ("months", Lean.toJson m.toInt),
      ("days", Lean.toJson d.toInt),
      ("microseconds", Lean.toJson u.toInt)
    ]
  | .json v => v
  | .jsonb v => v
  | .array vs _ => vs.map toJson |> Lean.Json.arr

public instance : Lean.ToJson SqlValue where
  toJson := toJson

/-- Short type tag name of a `SqlValue`, used in decode error messages. -/
public def kindName : SqlValue → String
  | .null => "null"
  | .bool _ => "bool"
  | .int16 _ => "int16"
  | .int32 _ => "int32"
  | .int64 _ => "int64"
  | .float32 _ => "float32"
  | .float64 _ => "float64"
  | .text _ => "text"
  | .bytea _ => "bytea"
  | .uuid _ => "uuid"
  | .timestamptz _ => "timestamptz"
  | .timestamp _ => "timestamp"
  | .date _ => "date"
  | .time _ => "time"
  | .decimal _ => "decimal"
  | .interval _ _ _ => "interval"
  | .json _ => "json"
  | .jsonb _ => "jsonb"
  | .array _ _ => "array"

/-- Check whether `v` is compatible with the expected logical `SqlTypeKind` (ignoring nullability). -/
public partial def matchesKind (v : SqlValue) (kind : SqlTypeKind) : Bool :=
  match v, kind with
  | .null, _ => true
  | .bool _, .boolean => true
  | .int16 _, .int16 => true
  | .int32 _, .int32 => true
  | .int64 _, .int64 => true
  | .float32 _, .float32 => true
  | .float64 _, .float64 => true
  | .text _, .text => true
  | .bytea _, .bytea => true
  | .uuid _, .uuid => true
  | .timestamptz _, .timestamp => true
  | .timestamp _, .plainDateTime => true
  | .date _, .plainDate => true
  | .time _, .plainTime => true
  | .decimal _, .decimal _ _ => true
  | .interval _ _ _, .interval => true
  | .json _, .json | .json _, .jsonb | .jsonb _, .json | .jsonb _, .jsonb => true
  | .array vs _, .array elemKind => vs.all (matchesKind · elemKind)
  | _, _ => false

end SqlValue

/-- Typeclass for encoding Lean values as typed `SqlValue`s. -/
public class ToSqlValue (α : Type) where
  toSqlValue : α → SqlValue

/-- Encode a value into a typed `SqlValue` using its `ToSqlValue` instance. -/
public def toSqlValue [ToSqlValue α] (v : α) : SqlValue :=
  ToSqlValue.toSqlValue v

public instance [ToSqlValue α] : CoeHead α SqlValue where
  coe := toSqlValue

public instance : ToSqlValue SqlValue where
  toSqlValue := id

public instance : ToSqlValue String where
  toSqlValue := .text

public instance : ToSqlValue Bool where
  toSqlValue := .bool

public instance : ToSqlValue Int16 where
  toSqlValue := .int16

public instance : ToSqlValue Int32 where
  toSqlValue := .int32

public instance : ToSqlValue Int64 where
  toSqlValue := .int64

public instance : ToSqlValue Float32 where
  toSqlValue := .float32

public instance : ToSqlValue Float where
  toSqlValue := .float64

public instance : ToSqlValue ByteArray where
  toSqlValue := .bytea

public def formatTimestampUtc (ts : Std.Time.Timestamp) : String :=
  let totalNanos : Int := ts.toNanosecondsSinceUnixEpoch.val
  let secInt : Int := totalNanos.fdiv 1000000000
  let subNanos : Nat := (totalNanos.fmod 1000000000).toNat
  let subMicros : Nat := subNanos / 1000
  let wholeTs := Std.Time.Timestamp.ofSecondsSinceUnixEpoch ⟨secInt⟩
  let base := Std.Time.DateTime.ofTimestampWithZone wholeTs .UTC |>.toISO8601String
  if subMicros == 0 then base
  else
    let s := toString subMicros
    let padded :=
      if s.length >= 6 then s
      else String.ofList (List.replicate (6 - s.length) '0') ++ s
    let body := if base.endsWith "Z" then (base.dropEnd 1).toString else base
    s!"{body}.{padded}Z"

public instance : ToSqlValue Std.Time.Timestamp where
  toSqlValue ts := formatTimestampUtc ts |> .timestamptz

public instance : ToSqlValue Std.Time.PlainDateTime where
  toSqlValue pdt :=
    pdt.toLeanDateTimeString |> .timestamp

public instance : ToSqlValue Std.Time.PlainDate where
  toSqlValue d :=
    d.toLeanDateString |> .date

public instance : ToSqlValue Std.Time.PlainTime where
  toSqlValue t :=
    t.toLeanTime24Hour |> .time

public instance : ToSqlValue Lean.Json where
  toSqlValue := .jsonb

public instance [ToSqlValue α] : ToSqlValue (Option α) where
  toSqlValue
    | none => .null
    | some v => toSqlValue v

public instance [ToSqlValue α] [SqlType α] : ToSqlValue (List α) where
  toSqlValue xs := .array (xs.toArray.map toSqlValue) (some (SqlType.sqlType α))

public instance [ToSqlValue α] [SqlType α] : ToSqlValue (Array α) where
  toSqlValue xs := .array (xs.map toSqlValue) (some (SqlType.sqlType α))

public instance (priority := low) [Lean.ToJson α] : ToSqlValue (List α) where
  toSqlValue xs := Lean.toJson xs |> .jsonb

public instance (priority := low) [Lean.ToJson α] : ToSqlValue (Array α) where
  toSqlValue xs := Lean.toJson xs |> .jsonb

/-- Typeclass for decoding a typed `SqlValue` into a Lean value. -/
public class FromSqlValue (α : Type) where
  fromSqlValue : SqlValue → Except String α

/-- Decode a `SqlValue` using its `FromSqlValue` instance. -/
public def fromSqlValue [FromSqlValue α] (v : SqlValue) : Except String α :=
  FromSqlValue.fromSqlValue v

public def expectMismatch (expected : String) (v : SqlValue) : Except String α :=
  .error s!"expected {expected}, got {v.kindName}"

public instance : FromSqlValue SqlValue where
  fromSqlValue := .ok

public instance : FromSqlValue String where
  fromSqlValue
    | .text s => .ok s
    | v => expectMismatch "text" v

public instance : FromSqlValue Bool where
  fromSqlValue
    | .bool b => .ok b
    | v => expectMismatch "bool" v

public instance : FromSqlValue Int16 where
  fromSqlValue
    | .int16 n => .ok n
    | v => expectMismatch "int16" v

public instance : FromSqlValue Int32 where
  fromSqlValue
    | .int32 n => .ok n
    | v => expectMismatch "int32" v

public instance : FromSqlValue Int64 where
  fromSqlValue
    | .int64 n => .ok n
    | v => expectMismatch "int64" v

public instance : FromSqlValue Float32 where
  fromSqlValue
    | .float32 f => .ok f
    | v => expectMismatch "float32" v

public instance : FromSqlValue Float where
  fromSqlValue
    | .float64 f => .ok f
    | v => expectMismatch "float64" v

public instance : FromSqlValue ByteArray where
  fromSqlValue
    | .bytea bs => .ok bs
    | v => expectMismatch "bytea" v

public instance : FromSqlValue Std.Time.Timestamp where
  fromSqlValue
    | .timestamptz s =>
      let withoutOffset :=
        if s.endsWith "+00:00" then (s.dropEnd 6).toString ++ "Z"
        else s
      let (normalized, extraNanosRes) : String × Except String Nat :=
        if withoutOffset.endsWith "Z" then
          let body := (withoutOffset.dropEnd 1).toString
          match body.splitOn "." with
          | [whole, frac] =>
            let fracDigits := frac.take 9 |>.toString
            if !fracDigits.toList.all Char.isDigit then
              (whole ++ "Z", .error s!"invalid fractional seconds in timestamptz '{s}'")
            else
              let padded := fracDigits ++ String.ofList (List.replicate (9 - fracDigits.length) '0')
              match padded.toNat? with
              | some ns => (whole ++ "Z", .ok ns)
              | none => (whole ++ "Z", .error s!"invalid fractional seconds in timestamptz '{s}'")
          | _ => (withoutOffset, .ok 0)
        else
          (withoutOffset, .ok 0)
      match extraNanosRes, Std.Time.DateTime.fromISO8601String normalized with
      | .error err, _ => .error err
      | .ok extraNanos, .ok dt =>
        let baseNanos : Int := dt.toTimestamp.toNanosecondsSinceUnixEpoch.val
        .ok (Std.Time.Timestamp.ofNanosecondsSinceUnixEpoch ⟨baseNanos + Int.ofNat extraNanos⟩)
      | _, .error err => .error s!"invalid timestamptz '{s}': {err}"
    | v => expectMismatch "timestamptz" v

public instance : FromSqlValue Std.Time.PlainDateTime where
  fromSqlValue
    | .timestamp s =>
      let normalized := s.replace " " "T"
      match Std.Time.PlainDateTime.fromLeanDateTimeString normalized with
      | .ok dt => .ok dt
      | .error err => .error s!"invalid timestamp '{s}': {err}"
    | v => expectMismatch "timestamp" v

public instance : FromSqlValue Std.Time.PlainDate where
  fromSqlValue
    | .date s =>
      match Std.Time.PlainDate.fromLeanDateString s with
      | .ok d => .ok d
      | .error err => .error s!"invalid date '{s}': {err}"
    | v => expectMismatch "date" v

public instance : FromSqlValue Std.Time.PlainTime where
  fromSqlValue
    | .time s =>
      match Std.Time.PlainTime.fromLeanTime24Hour s with
      | .ok t => .ok t
      | .error err => .error s!"invalid time '{s}': {err}"
    | v => expectMismatch "time" v

public instance : FromSqlValue Lean.Json where
  fromSqlValue
    | .jsonb j => .ok j
    | .json j => .ok j
    | v => expectMismatch "json/jsonb" v

public instance [FromSqlValue α] : FromSqlValue (Option α) where
  fromSqlValue
    | .null => .ok none
    | v => some <$> fromSqlValue v

public instance [FromSqlValue α] : FromSqlValue (List α) where
  fromSqlValue
    | .array vs _ => (vs.mapM fromSqlValue).map Array.toList
    | v => expectMismatch "array" v

public instance [FromSqlValue α] : FromSqlValue (Array α) where
  fromSqlValue
    | .array vs _ => vs.mapM fromSqlValue
    | v => expectMismatch "array" v

public instance (priority := low) [Lean.FromJson α] : FromSqlValue (List α) where
  fromSqlValue
    | .jsonb j => Lean.fromJson? j
    | .json j => Lean.fromJson? j
    | .array vs _ => (vs.mapM fun elem => Lean.fromJson? elem.toJson).map Array.toList
    | v => expectMismatch "json/jsonb/array" v

public instance (priority := low) [Lean.FromJson α] : FromSqlValue (Array α) where
  fromSqlValue
    | .jsonb j => Lean.fromJson? j
    | .json j => Lean.fromJson? j
    | .array vs _ => vs.mapM fun elem => Lean.fromJson? elem.toJson
    | v => expectMismatch "json/jsonb/array" v

/-- A single row returned by a SQL query, pairing column names with typed `SqlValue`s. -/
public structure SqlRow where
  columns : Array (String × SqlValue)
  deriving Repr, BEq, Inhabited

namespace SqlRow

/-- Look up the raw `SqlValue` for a column by name. -/
public def getRaw? (row : SqlRow) (col : String) : Option SqlValue :=
  row.columns.findSome? fun (name, val) => if name == col then some val else none

/-- Decode a named column using `FromSqlValue`. -/
public def get [FromSqlValue α] (row : SqlRow) (col : String) : Except String α := do
  let some val := row.getRaw? col
    | .error s!"missing column '{col}'"
  match fromSqlValue val with
  | .ok v => .ok v
  | .error err => .error s!"column '{col}': {err}"

/-- Decode a column by 0-based index using `FromSqlValue`. -/
public def getAt [FromSqlValue α] (row : SqlRow) (idx : Nat) : Except String α := do
  let some (col, val) := row.columns[idx]?
    | .error s!"column index {idx} out of bounds (row has {row.columns.size} columns)"
  match fromSqlValue val with
  | .ok v => .ok v
  | .error err => .error s!"column '{col}' (index {idx}): {err}"

public instance : Lean.ToJson SqlRow where
  toJson row :=
    row.columns.toList
      |>.map (fun (k, v) => (k, v.toJson))
      |> Lean.Json.mkObj

end SqlRow

end AppFrame.Sql
