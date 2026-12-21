module

public import Std.Time
public import Lean.Data.Json

namespace AppFrame.Sql

/-- Logical/storage SQL value used for bind parameters and decoded result columns. -/
public inductive SqlValue where
  | null
  | bool (v : Bool)
  | int16 (v : Int16)
  | int32 (v : Int32)
  | int64 (v : Int64)
  | float32 (v : Float32)
  | float64 (v : Float)
  | text (v : String)
  | bytes (v : ByteArray)
  | uuid (v : String)
  | timestamp (v : String)
  | plainDateTime (v : String)
  | plainDate (v : String)
  | plainTime (v : String)
  | decimal (v : String)
  | json (v : Lean.Json)
  | array (v : Array SqlValue) (elemType : Option String := none)

public partial def sqlValueBeq : SqlValue → SqlValue → Bool
  | .null, .null => true
  | .bool a, .bool b => a == b
  | .int16 a, .int16 b => a == b
  | .int32 a, .int32 b => a == b
  | .int64 a, .int64 b => a == b
  | .float32 a, .float32 b => a == b
  | .float64 a, .float64 b => a == b
  | .text a, .text b => a == b
  | .bytes a, .bytes b => a == b
  | .uuid a, .uuid b => a == b
  | .timestamp a, .timestamp b => a == b
  | .plainDateTime a, .plainDateTime b => a == b
  | .plainDate a, .plainDate b => a == b
  | .plainTime a, .plainTime b => a == b
  | .decimal a, .decimal b => a == b
  | .json a, .json b => a == b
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
  | .bytes v => f!"SqlValue.bytes {repr v.toList}"
  | .uuid v => f!"SqlValue.uuid {repr v}"
  | .timestamp v => f!"SqlValue.timestamp {repr v}"
  | .plainDateTime v => f!"SqlValue.plainDateTime {repr v}"
  | .plainDate v => f!"SqlValue.plainDate {repr v}"
  | .plainTime v => f!"SqlValue.plainTime {repr v}"
  | .decimal v => f!"SqlValue.decimal {repr v}"
  | .json v => f!"SqlValue.json {repr v.compress}"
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
  | .bytes v =>
    let hex := v.toList.foldl (init := "") fun acc b =>
      let hi := Nat.digitChar (b.toNat >>> 4)
      let lo := Nat.digitChar (b.toNat &&& 0xf)
      acc.push hi |>.push lo
    Lean.Json.str hex
  | .uuid v => Lean.Json.str v
  | .timestamp v => Lean.Json.str v
  | .plainDateTime v => Lean.Json.str v
  | .plainDate v => Lean.Json.str v
  | .plainTime v => Lean.Json.str v
  | .decimal v => Lean.Json.str v
  | .json v => v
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
  | .bytes _ => "bytes"
  | .uuid _ => "uuid"
  | .timestamp _ => "timestamp"
  | .plainDateTime _ => "plainDateTime"
  | .plainDate _ => "plainDate"
  | .plainTime _ => "plainTime"
  | .decimal _ => "decimal"
  | .json _ => "json"
  | .array _ _ => "array"

end SqlValue

/-- Format a UTC timestamp as a canonical ISO-8601 string with microsecond precision when non-zero. -/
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

/-- Parse an ISO-8601 UTC timestamp string (supporting `Z`, `+00:00`, and fractional seconds). -/
public def parseTimestampUtc (s : String) : Except String Std.Time.Timestamp :=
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
          (whole ++ "Z", .error s!"invalid fractional seconds in timestamp '{s}'")
        else
          let padded := fracDigits ++ String.ofList (List.replicate (9 - fracDigits.length) '0')
          match padded.toNat? with
          | some ns => (whole ++ "Z", .ok ns)
          | none => (whole ++ "Z", .error s!"invalid fractional seconds in timestamp '{s}'")
      | _ => (withoutOffset, .ok 0)
    else
      (withoutOffset, .ok 0)
  match extraNanosRes, Std.Time.DateTime.fromISO8601String normalized with
  | .error err, _ => .error err
  | .ok extraNanos, .ok dt =>
    let baseNanos : Int := dt.toTimestamp.toNanosecondsSinceUnixEpoch.val
    .ok (Std.Time.Timestamp.ofNanosecondsSinceUnixEpoch ⟨baseNanos + Int.ofNat extraNanos⟩)
  | _, .error err => .error s!"invalid timestamp '{s}': {err}"

public def expectMismatch (expected : String) (v : SqlValue) : Except String α :=
  .error s!"expected {expected}, got {v.kindName}"

/-- A single row returned by a SQL query, pairing column names with typed `SqlValue`s. -/
public structure SqlRow where
  columns : Array (String × SqlValue)
  deriving Repr, BEq, Inhabited

namespace SqlRow

/-- Look up the raw `SqlValue` for a column by name. -/
public def getRaw? (row : SqlRow) (col : String) : Option SqlValue :=
  row.columns.findSome? fun (name, val) => if name == col then some val else none

public instance : Lean.ToJson SqlRow where
  toJson row :=
    row.columns.toList
      |>.map (fun (k, v) => (k, v.toJson))
      |> Lean.Json.mkObj

end SqlRow

/-- Parse a `PlainTime` string in `HH:MM:SS` or `HH:MM:SS.fffffffff` format. -/
public def parsePlainTime (s : String) : Except String Std.Time.PlainTime :=
  let raw := s.trimAscii.toString
  match raw.splitOn "." with
  | [hms] => Std.Time.PlainTime.fromLeanTime24Hour hms
  | [hms, frac] =>
    match Std.Time.PlainTime.fromLeanTime24Hour hms with
    | .error err => .error err
    | .ok base =>
      if frac.isEmpty || !frac.toList.all Char.isDigit then
        .error s!"invalid fractional seconds '{frac}'"
      else
        let fracDigits := frac.take 9 |>.toString
        let padded := fracDigits ++ String.ofList (List.replicate (9 - fracDigits.length) '0')
        match padded.toNat? with
        | some ns =>
          if h : ns ≤ 999999999 then
            .ok (Std.Time.PlainTime.ofHourMinuteSecondsNano base.hour base.minute base.second ⟨ns, by omega⟩)
          else
            .error s!"fractional seconds out of range '{frac}'"
        | none => .error s!"invalid fractional seconds '{frac}'"
  | _ => .error s!"invalid plainTime format '{s}'"

/-- Parse a `PlainDateTime` string in `YYYY-MM-DD[T ]HH:MM:SS[.fffffffff]` format. -/
public def parsePlainDateTime (s : String) : Except String Std.Time.PlainDateTime :=
  let normalized := s.trimAscii.toString.replace " " "T"
  match normalized.splitOn "T" with
  | [datePart, timePart] =>
    match Std.Time.PlainDate.fromLeanDateString datePart, parsePlainTime timePart with
    | .ok d, .ok t => .ok { date := d, time := t }
    | .error err, _ => .error s!"invalid plainDateTime '{s}': {err}"
    | _, .error err => .error s!"invalid plainDateTime '{s}': {err}"
  | _ =>
    match Std.Time.PlainDateTime.fromLeanDateTimeString normalized with
    | .ok dt => .ok dt
    | .error err => .error s!"invalid plainDateTime '{s}': {err}"

end AppFrame.Sql
