module

public import AppFrame.Postgres.PgType
public import AppFrame.Postgres.SqlParam
public import AppFrame.Postgres.SqlValue
public import AppFrame.Postgres.PgTypes.Int2
public import AppFrame.Postgres.PgTypes.Int4
public import AppFrame.Postgres.PgTypes.Int8
public import AppFrame.Postgres.PgTypes.Float4
public import AppFrame.Postgres.PgTypes.Float8
public import AppFrame.Postgres.PgTypes.Money
public import AppFrame.Postgres.PgTypes.Decimal
public import AppFrame.Postgres.PgTypes.Text
public import AppFrame.Postgres.PgTypes.Bytea
public import AppFrame.Postgres.PgTypes.Timestamp
public import AppFrame.Postgres.PgTypes.Timestamptz
public import AppFrame.Postgres.PgTypes.Date
public import AppFrame.Postgres.PgTypes.Time
public import AppFrame.Postgres.PgTypes.Timetz
public import AppFrame.Postgres.PgTypes.Interval
public import AppFrame.Postgres.PgTypes.Boolean
public import AppFrame.Postgres.PgTypes.Uuid
public import AppFrame.Postgres.PgTypes.Jsonb
public import AppFrame.Postgres.PgTypes.Json
public import AppFrame.Postgres.PgTypes.Inet
public import AppFrame.Postgres.PgTypes.Cidr
public import AppFrame.Postgres.PgTypes.Macaddr
public import AppFrame.Postgres.PgTypes.Macaddr8
public import AppFrame.Postgres.PgTypes.Tsvector
public import AppFrame.Postgres.PgTypes.Tsquery
public import AppFrame.Postgres.PgTypes.Xml
public import AppFrame.Postgres.PgTypes.Point
public import AppFrame.Postgres.PgTypes.Line
public import AppFrame.Postgres.PgTypes.Lseg
public import AppFrame.Postgres.PgTypes.Box
public import AppFrame.Postgres.PgTypes.Path
public import AppFrame.Postgres.PgTypes.Polygon
public import AppFrame.Postgres.PgTypes.Circle
public import AppFrame.Postgres.PgTypes.PgLsn
public import AppFrame.Postgres.PgTypes.PgSnapshot

namespace AppFrame.Postgres.PgTypes

public instance : PgType Int2 where pgType := .int2
public instance : PgType Int4 where pgType := .int4
public instance : PgType Int8 where pgType := .int8
public instance : PgType Float4 where pgType := .float4
public instance : PgType Float8 where pgType := .float8
public instance : PgType Money where pgType := .money
public instance : PgType Decimal where pgType := .decimal
public instance : PgType Text where pgType := .text
public instance : PgType Bytea where pgType := .bytea
public instance : PgType Timestamp where pgType := .timestamp
public instance : PgType Timestamptz where pgType := .timestamptz
public instance : PgType Date where pgType := .date
public instance : PgType Time where pgType := .time
public instance : PgType Timetz where pgType := .timetz
public instance : PgType Interval where pgType := .interval
public instance : PgType Boolean where pgType := .boolean
public instance : PgType Uuid where pgType := .uuid
public instance : PgType Jsonb where pgType := .jsonb
public instance : PgType Json where pgType := .json
public instance : PgType Inet where pgType := .inet
public instance : PgType Cidr where pgType := .cidr
public instance : PgType Macaddr where pgType := .macaddr
public instance : PgType Macaddr8 where pgType := .macaddr8
public instance : PgType Tsvector where pgType := .tsvector
public instance : PgType Tsquery where pgType := .tsquery
public instance : PgType Xml where pgType := .xml
public instance : PgType Point where pgType := .point
public instance : PgType Line where pgType := .line
public instance : PgType Lseg where pgType := .lseg
public instance : PgType Box where pgType := .box
public instance : PgType Path where pgType := .path
public instance : PgType Polygon where pgType := .polygon
public instance : PgType Circle where pgType := .circle
public instance : PgType PgLsn where pgType := .pgLsn
public instance : PgType PgSnapshot where pgType := .pgSnapshot

-- ToSqlParam instances

public instance : ToSqlParam Int2 where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Int4 where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Int8 where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Float4 where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Float8 where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Money where toSqlParam v := .text v.value
public instance : ToSqlParam Decimal where toSqlParam v := .decimal v.value
public instance : ToSqlParam Text where toSqlParam v := .text v.value
public instance : ToSqlParam Bytea where toSqlParam v := .bytea v.value
public instance : ToSqlParam Timestamp where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Timestamptz where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Date where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Time where toSqlParam v := toSqlParam v.value
public instance : ToSqlParam Timetz where toSqlParam v := .text v.value
public instance : ToSqlParam Interval where toSqlParam v := .text v.value
public instance : ToSqlParam Boolean where toSqlParam v := .bool v.value
public instance : ToSqlParam Uuid where toSqlParam v := .uuid v.value
public instance : ToSqlParam Jsonb where toSqlParam v := .jsonb v.value
public instance : ToSqlParam Json where toSqlParam v := .json v.value
public instance : ToSqlParam Inet where toSqlParam v := .text v.value
public instance : ToSqlParam Cidr where toSqlParam v := .text v.value
public instance : ToSqlParam Macaddr where toSqlParam v := .text v.value
public instance : ToSqlParam Macaddr8 where toSqlParam v := .text v.value
public instance : ToSqlParam Tsvector where toSqlParam v := .text v.value
public instance : ToSqlParam Tsquery where toSqlParam v := .text v.value
public instance : ToSqlParam Xml where toSqlParam v := .text v.value
public instance : ToSqlParam Point where toSqlParam v := .text v.value
public instance : ToSqlParam Line where toSqlParam v := .text v.value
public instance : ToSqlParam Lseg where toSqlParam v := .text v.value
public instance : ToSqlParam Box where toSqlParam v := .text v.value
public instance : ToSqlParam Path where toSqlParam v := .text v.value
public instance : ToSqlParam Polygon where toSqlParam v := .text v.value
public instance : ToSqlParam Circle where toSqlParam v := .text v.value
public instance : ToSqlParam PgLsn where toSqlParam v := .text v.value
public instance : ToSqlParam PgSnapshot where toSqlParam v := .text v.value

-- FromSqlValue instances

public instance : FromSqlValue Int2 where
  fromSqlValue v := Int2.mk <$> fromSqlValue v

public instance : FromSqlValue Int4 where
  fromSqlValue v := Int4.mk <$> fromSqlValue v

public instance : FromSqlValue Int8 where
  fromSqlValue v := Int8.mk <$> fromSqlValue v

public instance : FromSqlValue Float4 where
  fromSqlValue v := Float4.mk <$> fromSqlValue v

public instance : FromSqlValue Float8 where
  fromSqlValue v := Float8.mk <$> fromSqlValue v

public instance : FromSqlValue Money where
  fromSqlValue v := Money.mk <$> fromSqlValue v

public instance : FromSqlValue Decimal where
  fromSqlValue
    | .decimal s => .ok ⟨s⟩
    | v => .error s!"expected decimal, got {v.kindName}"

public instance : FromSqlValue Text where
  fromSqlValue v := Text.mk <$> fromSqlValue v

public instance : FromSqlValue Bytea where
  fromSqlValue v := Bytea.mk <$> fromSqlValue v

public instance : FromSqlValue Timestamp where
  fromSqlValue v := Timestamp.mk <$> fromSqlValue v

public instance : FromSqlValue Timestamptz where
  fromSqlValue v := Timestamptz.mk <$> fromSqlValue v

public instance : FromSqlValue Date where
  fromSqlValue v := Date.mk <$> fromSqlValue v

public instance : FromSqlValue Time where
  fromSqlValue v := Time.mk <$> fromSqlValue v

public instance : FromSqlValue Timetz where
  fromSqlValue v := Timetz.mk <$> fromSqlValue v

public instance : FromSqlValue Interval where
  fromSqlValue
    | .interval m d u => .ok ⟨s!"{m} mons {d} days {u} us"⟩
    | .text s => .ok ⟨s⟩
    | v => .error s!"expected interval/text, got {v.kindName}"

public instance : FromSqlValue Boolean where
  fromSqlValue v := Boolean.mk <$> fromSqlValue v

public instance : FromSqlValue Uuid where
  fromSqlValue
    | .uuid s => .ok ⟨s⟩
    | v => .error s!"expected uuid, got {v.kindName}"

public instance : FromSqlValue Jsonb where
  fromSqlValue
    | .jsonb j => .ok ⟨j⟩
    | v => .error s!"expected jsonb, got {v.kindName}"

public instance : FromSqlValue Json where
  fromSqlValue
    | .json j => .ok ⟨j⟩
    | .jsonb j => .ok ⟨j⟩
    | v => .error s!"expected json, got {v.kindName}"

public instance : FromSqlValue Inet where fromSqlValue v := Inet.mk <$> fromSqlValue v
public instance : FromSqlValue Cidr where fromSqlValue v := Cidr.mk <$> fromSqlValue v
public instance : FromSqlValue Macaddr where fromSqlValue v := Macaddr.mk <$> fromSqlValue v
public instance : FromSqlValue Macaddr8 where fromSqlValue v := Macaddr8.mk <$> fromSqlValue v
public instance : FromSqlValue Tsvector where fromSqlValue v := Tsvector.mk <$> fromSqlValue v
public instance : FromSqlValue Tsquery where fromSqlValue v := Tsquery.mk <$> fromSqlValue v
public instance : FromSqlValue Xml where fromSqlValue v := Xml.mk <$> fromSqlValue v
public instance : FromSqlValue Point where fromSqlValue v := Point.mk <$> fromSqlValue v
public instance : FromSqlValue Line where fromSqlValue v := Line.mk <$> fromSqlValue v
public instance : FromSqlValue Lseg where fromSqlValue v := Lseg.mk <$> fromSqlValue v
public instance : FromSqlValue Box where fromSqlValue v := Box.mk <$> fromSqlValue v
public instance : FromSqlValue Path where fromSqlValue v := Path.mk <$> fromSqlValue v
public instance : FromSqlValue Polygon where fromSqlValue v := Polygon.mk <$> fromSqlValue v
public instance : FromSqlValue Circle where fromSqlValue v := Circle.mk <$> fromSqlValue v
public instance : FromSqlValue PgLsn where fromSqlValue v := PgLsn.mk <$> fromSqlValue v
public instance : FromSqlValue PgSnapshot where fromSqlValue v := PgSnapshot.mk <$> fromSqlValue v

end AppFrame.Postgres.PgTypes
