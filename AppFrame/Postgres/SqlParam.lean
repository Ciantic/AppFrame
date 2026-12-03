module

public import Std.Time
public import Lean.Data.Json

namespace AppFrame.Postgres

/-- Typed bind parameter sent from Lean to PostgreSQL. -/
public inductive SqlParam where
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
  | json (v : Lean.Json)
  | jsonb (v : Lean.Json)
  deriving BEq

public instance : Repr SqlParam where
  reprPrec p _ :=
    match p with
    | .null => "SqlParam.null"
    | .bool v => f!"SqlParam.bool {repr v}"
    | .int16 v => f!"SqlParam.int16 {repr v}"
    | .int32 v => f!"SqlParam.int32 {repr v}"
    | .int64 v => f!"SqlParam.int64 {repr v}"
    | .float32 v => f!"SqlParam.float32 {repr v}"
    | .float64 v => f!"SqlParam.float64 {repr v}"
    | .text v => f!"SqlParam.text {repr v}"
    | .bytea v => f!"SqlParam.bytea {repr v.toList}"
    | .uuid v => f!"SqlParam.uuid {repr v}"
    | .timestamptz v => f!"SqlParam.timestamptz {repr v}"
    | .timestamp v => f!"SqlParam.timestamp {repr v}"
    | .date v => f!"SqlParam.date {repr v}"
    | .time v => f!"SqlParam.time {repr v}"
    | .decimal v => f!"SqlParam.decimal {repr v}"
    | .json v => f!"SqlParam.json {repr v.compress}"
    | .jsonb v => f!"SqlParam.jsonb {repr v.compress}"

/-- Typeclass for encoding Lean values as typed PostgreSQL bind parameters (`SqlParam`). -/
public class ToSqlParam (α : Type) where
  toSqlParam : α → SqlParam

/-- Encode a value into a typed `SqlParam` using its `ToSqlParam` instance. -/
public def toSqlParam [ToSqlParam α] (v : α) : SqlParam :=
  ToSqlParam.toSqlParam v

public instance [ToSqlParam α] : CoeHead α SqlParam where
  coe := toSqlParam

public instance : ToSqlParam SqlParam where
  toSqlParam := id

public instance : ToSqlParam String where
  toSqlParam := .text

public instance : ToSqlParam Bool where
  toSqlParam := .bool

public instance : ToSqlParam Int16 where
  toSqlParam := .int16

public instance : ToSqlParam Int32 where
  toSqlParam := .int32

public instance : ToSqlParam Int64 where
  toSqlParam := .int64

public instance : ToSqlParam Float32 where
  toSqlParam := .float32

public instance : ToSqlParam Float where
  toSqlParam := .float64

public instance : ToSqlParam ByteArray where
  toSqlParam := .bytea

public instance : ToSqlParam Std.Time.Timestamp where
  toSqlParam ts :=
    Std.Time.DateTime.ofTimestampWithZone ts .UTC
      |>.toISO8601String
      |> .timestamptz

public instance : ToSqlParam Std.Time.PlainDateTime where
  toSqlParam pdt :=
    pdt.toLeanDateTimeString |> .timestamp

public instance : ToSqlParam Std.Time.PlainDate where
  toSqlParam d :=
    d.toLeanDateString |> .date

public instance : ToSqlParam Std.Time.PlainTime where
  toSqlParam t :=
    t.toLeanTime24Hour |> .time

public instance : ToSqlParam Lean.Json where
  toSqlParam := .jsonb

public instance [ToSqlParam α] : ToSqlParam (Option α) where
  toSqlParam
    | none => .null
    | some v => toSqlParam v

public instance [Lean.ToJson α] : ToSqlParam (List α) where
  toSqlParam xs := Lean.toJson xs |> .jsonb

public instance [Lean.ToJson α] : ToSqlParam (Array α) where
  toSqlParam xs := Lean.toJson xs |> .jsonb

end AppFrame.Postgres
