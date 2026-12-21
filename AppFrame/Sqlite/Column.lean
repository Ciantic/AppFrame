module

public import Std.Time
public import Lean.Data.Json
public import AppFrame.Sql.Column
public import AppFrame.Sqlite.Target
public import AppFrame.Sqlite.Codec
public import AppFrame.Primitives.UuidV7
public import AppFrame.Primitives.Decimal

namespace AppFrame.Sqlite

open AppFrame.Sql

public def sqliteUnsupportedOp? (op : String) : Option String :=
  match op with
  | "like" => some "SQLite does not support case-sensitive LIKE"
  | "overlaps" => some "SQLite does not support array overlaps"
  | "containsAll" => some "SQLite does not support array containsAll"
  | _ => none

public def sqliteCollectionUnsupportedOp? (op : String) : Option String :=
  match op with
  | "isNull" => none
  | other => some s!"SQLite does not support operator '{other}' on JSON/collection columns"

public def sqliteInt16Check (q : String) : Option String :=
  some s!"{q} BETWEEN -32768 AND 32767"

public def sqliteInt32Check (q : String) : Option String :=
  some s!"{q} BETWEEN -2147483648 AND 2147483647"

public def sqliteBoolCheck (q : String) : Option String :=
  some s!"{q} IN (0, 1)"

public def sqliteJsonCheck (q : String) : Option String :=
  some s!"json_valid({q})"

public def sqliteArrayCheck (q : String) : Option String :=
  some s!"json_valid({q}) AND json_type({q}) = 'array'"

public instance : SqlColumn .sqlite String where
  storage := .ok {
    ddlType := "TEXT"
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun
      | .str s => .ok (.text s)
      | j => .error s!"expected JSON string element for text array, got {j.compress}"
  }
  encode s := .ok (.text s)
  decode
    | .text s => .ok s
    | v => expectMismatch "text" v

public instance : SqlColumn .sqlite Bool where
  storage := .ok {
    ddlType := "INT"
    checkClause? := sqliteBoolCheck
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun
      | .bool b => .ok (.int64 (if b then 1 else 0))
      | j => .error s!"expected JSON boolean element for boolean array, got {j.compress}"
  }
  encode b := .ok (.int64 (if b then 1 else 0))
  decode
    | .int64 0 => .ok false
    | .int64 1 => .ok true
    | .bool b => .ok b
    | other => .error s!"expected SQLite boolean (0 or 1), got {reprStr other}"

public instance : SqlColumn .sqlite Int16 where
  storage := .ok {
    ddlType := "INT"
    checkClause? := sqliteInt16Check
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun j => do
      let n : Int ← Lean.fromJson? j
      if n < -32768 || n > 32767 then throw s!"array element {n} overflows int16"
      return .int64 (Int64.ofInt n)
  }
  encode n := .ok (.int64 (Int64.ofInt n.toInt))
  decode
    | .int64 n =>
      let i := n.toInt
      if i < -32768 || i > 32767 then .error s!"SQLite integer {i} overflows int16"
      else .ok (Int16.ofInt i)
    | .int16 n => .ok n
    | other => .error s!"expected SQLite integer for int16, got {other.kindName}"

public instance : SqlColumn .sqlite Int32 where
  storage := .ok {
    ddlType := "INT"
    checkClause? := sqliteInt32Check
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun j => do
      let n : Int ← Lean.fromJson? j
      if n < -2147483648 || n > 2147483647 then throw s!"array element {n} overflows int32"
      return .int64 (Int64.ofInt n)
  }
  encode n := .ok (.int64 (Int64.ofInt n.toInt))
  decode
    | .int64 n =>
      let i := n.toInt
      if i < -2147483648 || i > 2147483647 then .error s!"SQLite integer {i} overflows int32"
      else .ok (Int32.ofInt i)
    | .int32 n => .ok n
    | other => .error s!"expected SQLite integer for int32, got {other.kindName}"

public instance : SqlColumn .sqlite Int64 where
  storage := .ok {
    ddlType := "INT"
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun j => do
      let n : Int ← Lean.fromJson? j
      if n < -9223372036854775808 || n > 9223372036854775807 then throw s!"array element {n} overflows int64"
      return .int64 (Int64.ofInt n)
  }
  encode n := .ok (.int64 n)
  decode
    | .int64 n => .ok n
    | other => .error s!"expected SQLite integer for int64, got {other.kindName}"

public instance : SqlColumn .sqlite Float32 where
  storage := .ok {
    ddlType := "REAL"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode f := .ok (.float64 f.toFloat)
  decode
    | .float64 f => .ok f.toFloat32
    | .float32 f => .ok f
    | .int64 n => .ok (Float.ofInt n.toInt).toFloat32
    | other => .error s!"expected SQLite real for float32, got {other.kindName}"

public instance : SqlColumn .sqlite Float where
  storage := .ok {
    ddlType := "REAL"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode f := .ok (.float64 f)
  decode
    | .float64 f => .ok f
    | .int64 n => .ok (Float.ofInt n.toInt)
    | other => .error s!"expected SQLite real for float64, got {other.kindName}"

public instance : SqlColumn .sqlite ByteArray where
  storage := .ok {
    ddlType := "BLOB"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode bs := .ok (.bytes bs)
  decode
    | .bytes bs => .ok bs
    | other => .error s!"expected SQLite blob, got {other.kindName}"

public instance : SqlColumn .sqlite Std.Time.Timestamp where
  storage := .ok {
    ddlType := "INT"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode ts := .int64 <$> timestampToEpochMicros ts
  decode
    | .int64 us => .ok (epochMicrosToTimestamp us)
    | .timestamp s => parseTimestampUtc s
    | other => .error s!"expected SQLite integer microseconds for timestamp, got {other.kindName}"

public instance : SqlColumn .sqlite Std.Time.PlainDateTime where
  storage := .ok {
    ddlType := "TEXT"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode pdt := .text <$> normalizeLocalDateTime pdt.toLeanDateTimeString
  decode
    | .text s | .plainDateTime s => parsePlainDateTime s
    | other => .error s!"expected SQLite text for plainDateTime, got {other.kindName}"

public instance : SqlColumn .sqlite Std.Time.PlainDate where
  storage := .ok {
    ddlType := "TEXT"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode d := .ok (.text d.toLeanDateString)
  decode
    | .text s | .plainDate s =>
      match Std.Time.PlainDate.fromLeanDateString s with
      | .ok d => .ok d
      | .error err => .error s!"invalid plainDate '{s}': {err}"
    | other => .error s!"expected SQLite text for plainDate, got {other.kindName}"

public instance : SqlColumn .sqlite Std.Time.PlainTime where
  storage := .ok {
    ddlType := "TEXT"
    unsupportedOp? := sqliteUnsupportedOp?
  }
  encode t := .text <$> normalizeLocalTime t.toLeanTime24Hour
  decode
    | .text s | .plainTime s =>
      match parsePlainTime s with
      | .ok t => .ok t
      | .error err => .error s!"invalid plainTime '{s}': {err}"
    | other => .error s!"expected SQLite text for plainTime, got {other.kindName}"

public instance : SqlColumn .sqlite Lean.Json where
  storage := .ok {
    ddlType := "TEXT"
    checkClause? := sqliteJsonCheck
    isJson := true
    orderable := false
    unsupportedOp? := sqliteCollectionUnsupportedOp?
  }
  encode j := .ok (.text j.compress)
  decode
    | .text s =>
      match Lean.Json.parse s with
      | .ok j => .ok j
      | .error err => .error s!"invalid JSON text in SQLite column: {err}"
    | .json j => .ok j
    | other => .error s!"expected SQLite JSON text, got {other.kindName}"

public instance : SqlColumn .sqlite AppFrame.Primitives.UuidV7 where
  storage := .ok {
    ddlType := "TEXT"
    unsupportedOp? := sqliteUnsupportedOp?
    jsonElemDecode? := some fun
      | .str s => .ok (.text s.toLower)
      | j => .error s!"expected JSON string element for uuid array, got {j.compress}"
  }
  encode u := .ok (.text u.value.toLower)
  decode
    | .text s | .uuid s => .ok ⟨s.toLower⟩
    | other => .error s!"expected SQLite text for uuid, got {other.kindName}"

public instance {p s : Nat} : SqlColumn .sqlite (AppFrame.Primitives.Decimal p s) where
  storage :=
    if p == 0 || p > 18 || s > p then
      .error s!"decimal({p}, {s}) exceeds SQLite scaled-integer bounds (requires 1 <= p <= 18 and 0 <= s <= p)"
    else
      .ok {
        ddlType := "INT"
        unsupportedOp? := sqliteUnsupportedOp?
      }
  encode d := .int64 <$> encodeDecimalToScaledInt p s d.value
  decode
    | .int64 scaled => do
      let str ← decodeScaledIntToDecimal p s scaled
      return ⟨str⟩
    | .decimal str => .ok ⟨str⟩
    | other => .error s!"expected SQLite integer for decimal({p}, {s}), got {other.kindName}"

public def sqliteArrayStorage (elem : Except String ColumnStorage) : Except String ColumnStorage := do
  let e ← elem
  if e.jsonElemDecode?.isNone then
    throw s!"collection element type '{e.ddlType}' is not supported on SQLite"
  return {
    ddlType := "TEXT"
    checkClause? := sqliteArrayCheck
    emptyCollectionDefault? := some "'[]'"
    isArray := true
    orderable := false
    unsupportedOp? := sqliteCollectionUnsupportedOp?
  }

public instance [SqlColumn .sqlite α] : SqlColumn .sqlite (List α) where
  storage := sqliteArrayStorage (SqlColumn.storage (b := .sqlite) (α := α))
  encode xs := do
    let elemSt ← SqlColumn.storage (b := .sqlite) (α := α)
    if elemSt.jsonElemDecode?.isNone then
      throw s!"collection element type '{elemSt.ddlType}' is not supported on SQLite"
    let encoded ← xs.toArray.mapM fun x => do
      let sv ← SqlColumn.encode (b := .sqlite) x
      return match sv with
        | .int64 n =>
          if elemSt.checkClause? "x" == sqliteBoolCheck "x" then
            Lean.Json.bool (n != 0)
          else
            Lean.toJson n.toInt
        | other => other.toJson
    return .text (Lean.Json.arr encoded).compress
  decode
    | .text s => do
      let elemSt ← SqlColumn.storage (b := .sqlite) (α := α)
      let some decElem := elemSt.jsonElemDecode?
        | throw s!"collection element type '{elemSt.ddlType}' is not supported on SQLite"
      match Lean.Json.parse s with
      | .ok (.arr elems) =>
        let decoded ← elems.mapM fun j => do
          let sv ← decElem j
          SqlColumn.decode (b := .sqlite) sv
        return decoded.toList
      | .ok other => throw s!"expected JSON array in SQLite collection column, got {other.compress}"
      | .error err => throw s!"invalid JSON array in SQLite column: {err}"
    | .array vs _ => (vs.mapM (SqlColumn.decode (b := .sqlite))).map Array.toList
    | other => .error s!"expected SQLite JSON array text, got {other.kindName}"

public instance [SqlColumn .sqlite α] : SqlColumn .sqlite (Array α) where
  storage := sqliteArrayStorage (SqlColumn.storage (b := .sqlite) (α := α))
  encode xs := do
    let elemSt ← SqlColumn.storage (b := .sqlite) (α := α)
    if elemSt.jsonElemDecode?.isNone then
      throw s!"collection element type '{elemSt.ddlType}' is not supported on SQLite"
    let encoded ← xs.mapM fun x => do
      let sv ← SqlColumn.encode (b := .sqlite) x
      return match sv with
        | .int64 n =>
          if elemSt.checkClause? "x" == sqliteBoolCheck "x" then
            Lean.Json.bool (n != 0)
          else
            Lean.toJson n.toInt
        | other => other.toJson
    return .text (Lean.Json.arr encoded).compress
  decode
    | .text s => do
      let elemSt ← SqlColumn.storage (b := .sqlite) (α := α)
      let some decElem := elemSt.jsonElemDecode?
        | throw s!"collection element type '{elemSt.ddlType}' is not supported on SQLite"
      match Lean.Json.parse s with
      | .ok (.arr elems) =>
        elems.mapM fun j => do
          let sv ← decElem j
          SqlColumn.decode (b := .sqlite) sv
      | .ok other => throw s!"expected JSON array in SQLite collection column, got {other.compress}"
      | .error err => throw s!"invalid JSON array in SQLite column: {err}"
    | .array vs _ => vs.mapM (SqlColumn.decode (b := .sqlite))
    | other => .error s!"expected SQLite JSON array text, got {other.kindName}"

public instance (priority := low) {α : Type} [Lean.ToJson α] [Lean.FromJson α] :
    SqlColumn .sqlite (List α) where
  storage := .ok {
    ddlType := "TEXT"
    checkClause? := sqliteJsonCheck
    emptyCollectionDefault? := some "'[]'"
    isJson := true
    orderable := false
    unsupportedOp? := sqliteCollectionUnsupportedOp?
  }
  encode xs := .ok (.text (Lean.toJson xs).compress)
  decode
    | .text s => do
      let j ← Lean.Json.parse s
      Lean.fromJson? j
    | .json j => Lean.fromJson? j
    | .array vs _ => (vs.mapM fun elem => Lean.fromJson? elem.toJson).map Array.toList
    | other => .error s!"expected SQLite JSON text, got {other.kindName}"

public instance (priority := low) {α : Type} [Lean.ToJson α] [Lean.FromJson α] :
    SqlColumn .sqlite (Array α) where
  storage := .ok {
    ddlType := "TEXT"
    checkClause? := sqliteJsonCheck
    emptyCollectionDefault? := some "'[]'"
    isJson := true
    orderable := false
    unsupportedOp? := sqliteCollectionUnsupportedOp?
  }
  encode xs := .ok (.text (Lean.toJson xs).compress)
  decode
    | .text s => do
      let j ← Lean.Json.parse s
      Lean.fromJson? j
    | .json j => Lean.fromJson? j
    | .array vs _ => vs.mapM fun elem => Lean.fromJson? elem.toJson
    | other => .error s!"expected SQLite JSON text, got {other.kindName}"

end AppFrame.Sqlite
