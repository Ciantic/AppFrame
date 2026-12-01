module

public import AppFrame.Postgres.PgType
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

end AppFrame.Postgres.PgTypes
