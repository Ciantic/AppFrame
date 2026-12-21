module

public import AppFrame.Sql
public import AppFrame.Sqlite.Target

namespace AppFrame.Sqlite

open AppFrame.Sql

/-- Quote a SQLite identifier with double quotes, escaping embedded quotes. -/
public def quoteIdent (ident : String) : String :=
  "\"" ++ ident.replace "\"" "\"\"" ++ "\""

/-- Quote a SQLite table reference, rejecting explicit PostgreSQL-style schema namespaces. -/
public def quoteTable (table : TableSchema) : Except PlanError String :=
  match table.schemaName with
  | none => .ok (quoteIdent table.name)
  | some ns =>
    if ns.isEmpty then .ok (quoteIdent table.name)
    else .error (.unsupportedFeature .sqlite "schema namespace"
      s!"table '{table.name}' specifies schema namespace '{ns}'")

/-- Validate whether a logical `SqlTypeKind` is supported as an element inside a 1D SQLite JSON collection. -/
public def isSupportedArrayElem : SqlTypeKind → Bool
  | .text | .uuid | .boolean | .int16 | .int32 | .int64 => true
  | _ => false

/-- Validate a column's logical `SqlTypeKind` for SQLite and return its `STRICT` physical type name. -/
public def physicalType (modelName fieldName : String) (kind : SqlTypeKind) :
    Except PlanError String :=
  match kind with
  | .int16 | .int32 | .int64 | .boolean | .timestamp => .ok "INT"
  | .float32 | .float64 => .ok "REAL"
  | .bytea => .ok "BLOB"
  | .text | .uuid | .plainDate | .plainTime | .plainDateTime | .json | .jsonb => .ok "TEXT"
  | .decimal (some p) (some s) =>
    if p == 0 || p > 18 || s < 0 || s > (p : Int) then
      .error (.unsupportedType .sqlite modelName fieldName
        s!"decimal({p}, {s}) exceeds SQLite scaled-integer bounds (requires 1 <= p <= 18 and 0 <= s <= p)")
    else
      .ok "INT"
  | .decimal _ _ =>
    .error (.unsupportedType .sqlite modelName fieldName
      "unbounded decimal is not supported on SQLite (requires explicit precision <= 18 and scale)")
  | .array elem =>
    if isSupportedArrayElem elem then
      .ok "TEXT"
    else
      .error (.unsupportedType .sqlite modelName fieldName
        s!"collection element type '{elem}' is not supported on SQLite")
  | other =>
    .error (.unsupportedType .sqlite modelName fieldName
      s!"PostgreSQL-specific type '{other}' is not supported on SQLite")

private def pow10 (n : Nat) : Int :=
  let rec go : Nat → Int → Int
    | 0, acc => acc
    | k + 1, acc => go k (acc * 10)
  go n 1

/-- Parse a decimal string into a checked scaled `Int64` for `Decimal p s` (`1 ≤ p ≤ 18, 0 ≤ s ≤ p`). -/
public def encodeDecimalToScaledInt (p : Nat) (s : Nat) (raw : String) : Except String Int64 := do
  if p == 0 || p > 18 || s > p then
    throw s!"unsupported SQLite decimal({p}, {s})"
  let trimmed := raw.trimAscii.toString
  if trimmed.isEmpty then
    throw "empty decimal string"
  let (neg, body) :=
    if trimmed.startsWith "-" then (true, (trimmed.drop 1).toString)
    else (false, trimmed)
  let (intStr, fracStr) ← match body.splitOn "." with
    | [i] => pure (i, "")
    | [i, f] =>
      if s == 0 then throw s!"decimal({p}, 0) does not allow fractional digits: '{raw}'"
      pure (i, f)
    | _ => throw s!"invalid decimal string '{raw}'"
  if intStr.isEmpty || !intStr.toList.all Char.isDigit then
    throw s!"invalid integer part in decimal '{raw}'"
  if !fracStr.toList.all Char.isDigit then
    throw s!"invalid fractional part in decimal '{raw}'"
  if fracStr.length > s then
    throw s!"decimal '{raw}' exceeds scale {s}"
  let intLimit := p - s
  let strippedInt := intStr.dropWhile (· == '0') |>.toString
  if strippedInt.length > intLimit then
    throw s!"decimal '{raw}' exceeds precision {p} with scale {s}"
  let paddedFrac := fracStr ++ String.ofList (List.replicate (s - fracStr.length) '0')
  let combined := (if strippedInt.isEmpty then "0" else strippedInt) ++ paddedFrac
  let some magNat := combined.toNat?
    | throw s!"failed to parse decimal digits '{combined}'"
  let signed : Int := if neg && magNat != 0 then -(Int.ofNat magNat) else Int.ofNat magNat
  let maxVal := pow10 p - 1
  if signed < -maxVal || signed > maxVal then
    throw s!"decimal '{raw}' out of range for decimal({p}, {s})"
  return Int64.ofInt signed

/-- Format a scaled `Int64` back into a canonical fixed-scale decimal string for `Decimal p s`. -/
public def decodeScaledIntToDecimal (p : Nat) (s : Nat) (v : Int64) : Except String String := do
  if p == 0 || p > 18 || s > p then
    throw s!"unsupported SQLite decimal({p}, {s})"
  let n : Int := v.toInt
  let maxVal := pow10 p - 1
  if n < -maxVal || n > maxVal then
    throw s!"stored scaled integer {n} out of range for decimal({p}, {s})"
  if n == 0 then
    if s == 0 then return "0"
    else return "0." ++ String.ofList (List.replicate s '0')
  let neg := n < 0
  let absN : Nat := n.natAbs
  let signStr := if neg then "-" else ""
  if s == 0 then
    return signStr ++ toString absN
  let scaleFactor : Nat := (pow10 s).toNat
  let intPart := absN / scaleFactor
  let fracPart := absN % scaleFactor
  let fracRaw := toString fracPart
  let fracPadded := String.ofList (List.replicate (s - fracRaw.length) '0') ++ fracRaw
  return s!"{signStr}{intPart}.{fracPadded}"

private def padNat (width : Nat) (n : Nat) : String :=
  let s := toString n
  if s.length >= width then s
  else String.ofList (List.replicate (width - s.length) '0') ++ s

/-- Floor nanoseconds to UTC epoch microseconds (`Int64`), rejecting overflow. -/
public def timestampToEpochMicros (ts : Std.Time.Timestamp) : Except String Int64 := do
  let nanos : Int := ts.toNanosecondsSinceUnixEpoch.val
  -- Euclidean floor division by 1000 (handles negative pre-epoch timestamps properly)
  let micros : Int := nanos.fdiv 1000
  if micros < -9223372036854775808 || micros > 9223372036854775807 then
    throw s!"timestamp microseconds {micros} overflows signed 64-bit integer"
  return Int64.ofInt micros

/-- Convert signed UTC epoch microseconds (`Int64`) to an ISO-8601 UTC string for `SqlValue.timestamptz`. -/
public def epochMicrosToTimestamp (us : Int64) : Std.Time.Timestamp :=
  let nanos : Int := us.toInt * 1000
  Std.Time.Timestamp.ofNanosecondsSinceUnixEpoch ⟨nanos⟩

/-- Convert a `SqlValue.timestamptz` ISO-8601 string into signed UTC epoch microseconds (`Int64`). -/
public def parseTimestamptzToMicros (raw : String) : Except String Int64 := do
  let s := raw.trimAscii.toString
  let withoutOffset :=
    if s.endsWith "+00:00" then (s.dropEnd 6).toString ++ "Z"
    else s
  let (baseStr, extraMicros) ←
    if withoutOffset.endsWith "Z" then
      let body := (withoutOffset.dropEnd 1).toString
      match body.splitOn "." with
      | [whole, frac] =>
        let fracDigits := frac.take 6 |>.toString
        if !fracDigits.toList.all Char.isDigit then
          throw s!"invalid fractional seconds in timestamp '{raw}'"
        let padded := fracDigits ++ String.ofList (List.replicate (6 - fracDigits.length) '0')
        let some us := padded.toNat?
          | throw s!"invalid fractional seconds in timestamp '{raw}'"
        pure (whole ++ "Z", us)
      | _ => pure (withoutOffset, 0)
    else
      pure (withoutOffset, 0)
  match Std.Time.DateTime.fromISO8601String baseStr with
  | .ok dt =>
    let baseMicros ← timestampToEpochMicros dt.toTimestamp
    let total : Int := baseMicros.toInt + Int.ofNat extraMicros
    if total < -9223372036854775808 || total > 9223372036854775807 then
      throw s!"timestamp '{raw}' overflows signed 64-bit microseconds"
    return Int64.ofInt total
  | .error err =>
    throw s!"invalid timestamptz '{raw}': {err}"

/-- Format signed UTC epoch microseconds (`Int64`) as canonical ISO-8601 UTC string. -/
public def formatMicrosToTimestamptz (us : Int64) : String :=
  AppFrame.Sql.formatTimestampUtc (epochMicrosToTimestamp us)

/-- Normalize a local time string to fixed-width `HH:MM:SS.ffffff`. -/
public def normalizeLocalTime (raw : String) : Except String String := do
  let s := raw.trimAscii.toString
  match s.splitOn "." with
  | [hms] =>
    if hms.length != 8 then throw s!"invalid local time '{raw}'"
    return hms ++ ".000000"
  | [hms, frac] =>
    if hms.length != 8 then throw s!"invalid local time '{raw}'"
    let f6 := frac.take 6 |>.toString
    if !f6.toList.all Char.isDigit then throw s!"invalid fractional time '{raw}'"
    return hms ++ "." ++ f6 ++ String.ofList (List.replicate (6 - f6.length) '0')
  | _ => throw s!"invalid local time '{raw}'"

/-- Normalize a local datetime string to fixed-width `YYYY-MM-DDTHH:MM:SS.ffffff`. -/
public def normalizeLocalDateTime (raw : String) : Except String String := do
  let s := raw.trimAscii.toString.replace " " "T"
  match s.splitOn "T" with
  | [datePart, timePart] =>
    if datePart.length != 10 then throw s!"invalid local datetime '{raw}'"
    let normTime ← normalizeLocalTime timePart
    return s!"{datePart}T{normTime}"
  | _ => throw s!"invalid local datetime '{raw}'"

/-- Encode a logical `SqlValue` into a SQLite storage `SqlValue` (`null`, `int64`, `float64`, `text`, `bytea`)
according to its expected logical `SqlTypeKind`. -/
public partial def encodeStorageValue (v : SqlValue) (kind? : Option SqlTypeKind := none) :
    Except String SqlValue := do
  match v with
  | .null => return .null
  | .bool b => return .int64 (if b then 1 else 0)
  | .int16 n => return .int64 (Int64.ofInt n.toInt)
  | .int32 n => return .int64 (Int64.ofInt n.toInt)
  | .int64 n => return .int64 n
  | .float32 f => return .float64 f.toFloat
  | .float64 f => return .float64 f
  | .text s => return .text s
  | .bytea bs => return .bytea bs
  | .uuid s => return .text s.toLower
  | .timestamptz s =>
    let us ← parseTimestamptzToMicros s
    return .int64 us
  | .timestamp s =>
    let norm ← normalizeLocalDateTime s
    return .text norm
  | .date s => return .text s
  | .time s =>
    let norm ← normalizeLocalTime s
    return .text norm
  | .decimal s =>
    match kind? with
    | some (.decimal (some p) (some sc)) =>
      if sc < 0 then throw s!"negative decimal scale {sc} unsupported on SQLite"
      let scaled ← encodeDecimalToScaledInt p sc.toNat s
      return .int64 scaled
    | _ =>
      -- Fallback when no column metadata is attached (e.g. raw query)
      return .text s
  | .interval _ _ _ =>
    throw "PostgreSQL interval values are not supported on SQLite"
  | .json j | .jsonb j =>
    return .text j.compress
  | .array vs _ =>
    let jsonElems := vs.map SqlValue.toJson
    return .text (Lean.Json.arr jsonElems).compress

/-- Decode a JSON element into a typed logical `SqlValue` for a 1D SQLite collection. -/
private def decodeJsonArrayElem (elemKind : SqlTypeKind) (j : Lean.Json) : Except String SqlValue := do
  if j.isNull then
    return .null
  match elemKind with
  | .text =>
    match j with
    | .str s => return .text s
    | _ => throw s!"expected JSON string element for text array, got {j.compress}"
  | .uuid =>
    match j with
    | .str s => return .uuid s.toLower
    | _ => throw s!"expected JSON string element for uuid array, got {j.compress}"
  | .boolean =>
    match j with
    | .bool b => return .bool b
    | _ => throw s!"expected JSON boolean element for boolean array, got {j.compress}"
  | .int16 =>
    let n : Int ← Lean.fromJson? j
    if n < -32768 || n > 32767 then throw s!"array element {n} overflows int16"
    return .int16 (Int16.ofInt n)
  | .int32 =>
    let n : Int ← Lean.fromJson? j
    if n < -2147483648 || n > 2147483647 then throw s!"array element {n} overflows int32"
    return .int32 (Int32.ofInt n)
  | .int64 =>
    let n : Int ← Lean.fromJson? j
    if n < -9223372036854775808 || n > 9223372036854775807 then throw s!"array element {n} overflows int64"
    return .int64 (Int64.ofInt n)
  | other =>
    throw s!"unsupported SQLite array element kind '{other}'"

/-- Normalize a raw SQLite storage `SqlValue` back into the logical `SqlValue` described by `(kind, nullable)`. -/
public def decodeStorageValue (raw : SqlValue) (kind : SqlTypeKind) (nullable : Bool) :
    Except String SqlValue := do
  match raw with
  | .null =>
    if nullable then return .null
    else throw s!"unexpected SQL NULL for non-nullable column of kind '{kind}'"
  | _ =>
    match kind with
    | .boolean =>
      match raw with
      | .int64 0 => return .bool false
      | .int64 1 => return .bool true
      | .bool b => return .bool b
      | other => throw s!"expected SQLite boolean (0 or 1), got {reprStr other}"
    | .int16 =>
      match raw with
      | .int64 n =>
        let i := n.toInt
        if i < -32768 || i > 32767 then throw s!"SQLite integer {i} overflows int16"
        return .int16 (Int16.ofInt i)
      | .int16 n => return .int16 n
      | other => throw s!"expected SQLite integer for int16, got {other.kindName}"
    | .int32 =>
      match raw with
      | .int64 n =>
        let i := n.toInt
        if i < -2147483648 || i > 2147483647 then throw s!"SQLite integer {i} overflows int32"
        return .int32 (Int32.ofInt i)
      | .int32 n => return .int32 n
      | other => throw s!"expected SQLite integer for int32, got {other.kindName}"
    | .int64 =>
      match raw with
      | .int64 n => return .int64 n
      | other => throw s!"expected SQLite integer for int64, got {other.kindName}"
    | .float32 =>
      match raw with
      | .float64 f => return .float32 f.toFloat32
      | .float32 f => return .float32 f
      | .int64 n => return .float32 (Float.ofInt n.toInt).toFloat32
      | other => throw s!"expected SQLite real for float32, got {other.kindName}"
    | .float64 =>
      match raw with
      | .float64 f => return .float64 f
      | .int64 n => return .float64 (Float.ofInt n.toInt)
      | other => throw s!"expected SQLite real for float64, got {other.kindName}"
    | .text =>
      match raw with
      | .text s => return .text s
      | other => throw s!"expected SQLite text, got {other.kindName}"
    | .bytea =>
      match raw with
      | .bytea bs => return .bytea bs
      | other => throw s!"expected SQLite blob, got {other.kindName}"
    | .uuid =>
      match raw with
      | .text s => return .uuid s.toLower
      | .uuid s => return .uuid s.toLower
      | other => throw s!"expected SQLite text for uuid, got {other.kindName}"
    | .timestamp =>
      match raw with
      | .int64 us => return .timestamptz (formatMicrosToTimestamptz us)
      | .timestamptz s => return .timestamptz s
      | other => throw s!"expected SQLite integer microseconds for timestamp, got {other.kindName}"
    | .plainDateTime =>
      match raw with
      | .text s => return .timestamp s
      | .timestamp s => return .timestamp s
      | other => throw s!"expected SQLite text for plainDateTime, got {other.kindName}"
    | .plainDate =>
      match raw with
      | .text s => return .date s
      | .date s => return .date s
      | other => throw s!"expected SQLite text for plainDate, got {other.kindName}"
    | .plainTime =>
      match raw with
      | .text s => return .time s
      | .time s => return .time s
      | other => throw s!"expected SQLite text for plainTime, got {other.kindName}"
    | .decimal (some p) (some sc) =>
      if sc < 0 then throw s!"negative decimal scale {sc} unsupported on SQLite"
      match raw with
      | .int64 scaled =>
        let str ← decodeScaledIntToDecimal p sc.toNat scaled
        return .decimal str
      | .decimal s => return .decimal s
      | other => throw s!"expected SQLite integer for decimal({p}, {sc}), got {other.kindName}"
    | .json | .jsonb =>
      match raw with
      | .text s =>
        match Lean.Json.parse s with
        | .ok j => return .jsonb j
        | .error err => throw s!"invalid JSON text in SQLite column: {err}"
      | .jsonb j => return .jsonb j
      | .json j => return .jsonb j
      | other => throw s!"expected SQLite JSON text, got {other.kindName}"
    | .array elemKind =>
      match raw with
      | .text s =>
        match Lean.Json.parse s with
        | .ok (.arr elems) =>
          let decoded ← elems.mapM (decodeJsonArrayElem elemKind)
          return .array decoded (some elemKind)
        | .ok other => throw s!"expected JSON array in SQLite collection column, got {other.compress}"
        | .error err => throw s!"invalid JSON array in SQLite column: {err}"
      | .array vs _ => return .array vs (some elemKind)
      | other => throw s!"expected SQLite JSON array text, got {other.kindName}"
    | other =>
      throw s!"unsupported SQLite result column kind '{other}'"

end AppFrame.Sqlite
