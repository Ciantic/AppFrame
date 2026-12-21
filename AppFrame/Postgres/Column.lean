module

public import Std.Time
public import Lean.Data.Json
public import AppFrame.Sql.Column
public import AppFrame.Postgres.Target
public import AppFrame.Primitives.UuidV7
public import AppFrame.Primitives.Decimal

namespace AppFrame.Postgres

open AppFrame.Sql

public def pgSimpleStorage (ddlType : String) (isJson : Bool := false) : ColumnStorage :=
  { ddlType, isJson }

public instance : SqlColumn .postgres String where
  storage := .ok (pgSimpleStorage "text")
  encode s := .ok (.text s)
  decode
    | .text s => .ok s
    | v => expectMismatch "text" v

public instance : SqlColumn .postgres Bool where
  storage := .ok (pgSimpleStorage "boolean")
  encode b := .ok (.bool b)
  decode
    | .bool b => .ok b
    | v => expectMismatch "bool" v

public instance : SqlColumn .postgres Int16 where
  storage := .ok (pgSimpleStorage "int2")
  encode n := .ok (.int16 n)
  decode
    | .int16 n => .ok n
    | v => expectMismatch "int16" v

public instance : SqlColumn .postgres Int32 where
  storage := .ok (pgSimpleStorage "int4")
  encode n := .ok (.int32 n)
  decode
    | .int32 n => .ok n
    | v => expectMismatch "int32" v

public instance : SqlColumn .postgres Int64 where
  storage := .ok (pgSimpleStorage "int8")
  encode n := .ok (.int64 n)
  decode
    | .int64 n => .ok n
    | v => expectMismatch "int64" v

public instance : SqlColumn .postgres Float32 where
  storage := .ok (pgSimpleStorage "float4")
  encode f := .ok (.float32 f)
  decode
    | .float32 f => .ok f
    | v => expectMismatch "float32" v

public instance : SqlColumn .postgres Float where
  storage := .ok (pgSimpleStorage "float8")
  encode f := .ok (.float64 f)
  decode
    | .float64 f => .ok f
    | v => expectMismatch "float64" v

public instance : SqlColumn .postgres ByteArray where
  storage := .ok (pgSimpleStorage "bytea")
  encode bs := .ok (.bytes bs)
  decode
    | .bytes bs => .ok bs
    | v => expectMismatch "bytes" v

public instance : SqlColumn .postgres Std.Time.Timestamp where
  storage := .ok (pgSimpleStorage "timestamptz")
  encode ts := .ok (.timestamp (formatTimestampUtc ts))
  decode
    | .timestamp s => parseTimestampUtc s
    | v => expectMismatch "timestamp" v

public instance : SqlColumn .postgres Std.Time.PlainDateTime where
  storage := .ok (pgSimpleStorage "timestamp")
  encode pdt := .ok (.plainDateTime pdt.toLeanDateTimeString)
  decode
    | .plainDateTime s => parsePlainDateTime s
    | v => expectMismatch "plainDateTime" v

public instance : SqlColumn .postgres Std.Time.PlainDate where
  storage := .ok (pgSimpleStorage "date")
  encode d := .ok (.plainDate d.toLeanDateString)
  decode
    | .plainDate s =>
      match Std.Time.PlainDate.fromLeanDateString s with
      | .ok d => .ok d
      | .error err => .error s!"invalid plainDate '{s}': {err}"
    | v => expectMismatch "plainDate" v

public instance : SqlColumn .postgres Std.Time.PlainTime where
  storage := .ok (pgSimpleStorage "time")
  encode t := .ok (.plainTime t.toLeanTime24Hour)
  decode
    | .plainTime s =>
      match parsePlainTime s with
      | .ok t => .ok t
      | .error err => .error s!"invalid plainTime '{s}': {err}"
    | v => expectMismatch "plainTime" v

public instance : SqlColumn .postgres Lean.Json where
  storage := .ok (pgSimpleStorage "jsonb" (isJson := true))
  encode j := .ok (.json j)
  decode
    | .json j => .ok j
    | v => expectMismatch "json" v

public instance : SqlColumn .postgres AppFrame.Primitives.UuidV7 where
  storage := .ok (pgSimpleStorage "uuid")
  encode u := .ok (.uuid u.value)
  decode
    | .uuid s => .ok ⟨s⟩
    | v => expectMismatch "uuid" v

public instance {p s : Nat} : SqlColumn .postgres (AppFrame.Primitives.Decimal p s) where
  storage := .ok (pgSimpleStorage s!"numeric({p}, {s})")
  encode d := .ok (.decimal d.value)
  decode
    | .decimal str => .ok ⟨str⟩
    | v => expectMismatch "decimal" v

public def pgArrayStorage (elem : Except String ColumnStorage) : Except String ColumnStorage := do
  let e ← elem
  return {
    ddlType := s!"{e.ddlType}[]"
    emptyCollectionDefault? := some ("'{}'::" ++ e.ddlType ++ "[]")
    isArray := true
    arrayElemDdlType? := some e.ddlType
  }

public instance [SqlColumn .postgres α] : SqlColumn .postgres (List α) where
  storage := pgArrayStorage (SqlColumn.storage (b := .postgres) (α := α))
  encode xs := do
    let elem ← SqlColumn.storage (b := .postgres) (α := α)
    let encoded ← xs.toArray.mapM (SqlColumn.encode (b := .postgres))
    return .array encoded (some elem.ddlType)
  decode
    | .array vs _ => (vs.mapM (SqlColumn.decode (b := .postgres))).map Array.toList
    | v => expectMismatch "array" v

public instance [SqlColumn .postgres α] : SqlColumn .postgres (Array α) where
  storage := pgArrayStorage (SqlColumn.storage (b := .postgres) (α := α))
  encode xs := do
    let elem ← SqlColumn.storage (b := .postgres) (α := α)
    let encoded ← xs.mapM (SqlColumn.encode (b := .postgres))
    return .array encoded (some elem.ddlType)
  decode
    | .array vs _ => vs.mapM (SqlColumn.decode (b := .postgres))
    | v => expectMismatch "array" v

public instance (priority := low) {α : Type} [Lean.ToJson α] [Lean.FromJson α] :
    SqlColumn .postgres (List α) where
  storage := .ok {
    ddlType := "jsonb"
    emptyCollectionDefault? := some "'[]'::jsonb"
    isJson := true
  }
  encode xs := .ok (.json (Lean.toJson xs))
  decode
    | .json j => Lean.fromJson? j
    | .array vs _ => (vs.mapM fun elem => Lean.fromJson? elem.toJson).map Array.toList
    | v => expectMismatch "json/array" v

public instance (priority := low) {α : Type} [Lean.ToJson α] [Lean.FromJson α] :
    SqlColumn .postgres (Array α) where
  storage := .ok {
    ddlType := "jsonb"
    emptyCollectionDefault? := some "'[]'::jsonb"
    isJson := true
  }
  encode xs := .ok (.json (Lean.toJson xs))
  decode
    | .json j => Lean.fromJson? j
    | .array vs _ => vs.mapM fun elem => Lean.fromJson? elem.toJson
    | v => expectMismatch "json/array" v

end AppFrame.Postgres
