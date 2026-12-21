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

/-- Convert signed UTC epoch microseconds (`Int64`) to a `Std.Time.Timestamp`. -/
public def epochMicrosToTimestamp (us : Int64) : Std.Time.Timestamp :=
  let nanos : Int := us.toInt * 1000
  Std.Time.Timestamp.ofNanosecondsSinceUnixEpoch ⟨nanos⟩

/-- Convert a `SqlValue.timestamp` ISO-8601 string into signed UTC epoch microseconds (`Int64`). -/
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
    throw s!"invalid timestamp '{raw}': {err}"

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

end AppFrame.Sqlite
