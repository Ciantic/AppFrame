import AppFrame.Postgres.PgType
import AppFrame.Postgres.PgTypes.Int2
import AppFrame.Postgres.PgTypes.Int4
import AppFrame.Postgres.PgTypes.Int8
import AppFrame.Postgres.PgTypes.Float4
import AppFrame.Postgres.PgTypes.Float8
import AppFrame.Postgres.PgTypes.Money
import AppFrame.Postgres.PgTypes.Decimal
import AppFrame.Postgres.PgTypes.Text
import AppFrame.Postgres.PgTypes.Bytea
import AppFrame.Postgres.PgTypes.Timestamp
import AppFrame.Postgres.PgTypes.Timestamptz
import AppFrame.Postgres.PgTypes.Date
import AppFrame.Postgres.PgTypes.Time
import AppFrame.Postgres.PgTypes.Timetz
import AppFrame.Postgres.PgTypes.Interval
import AppFrame.Postgres.PgTypes.Boolean
import AppFrame.Postgres.PgTypes.Uuid
import AppFrame.Postgres.PgTypes.Jsonb
import AppFrame.Postgres.PgTypes.Json
import AppFrame.Postgres.PgTypes.Inet
import AppFrame.Postgres.PgTypes.Cidr
import AppFrame.Postgres.PgTypes.Macaddr
import AppFrame.Postgres.PgTypes.Macaddr8
import AppFrame.Postgres.PgTypes.Tsvector
import AppFrame.Postgres.PgTypes.Tsquery
import AppFrame.Postgres.PgTypes.Xml
import AppFrame.Postgres.PgTypes.Point
import AppFrame.Postgres.PgTypes.Line
import AppFrame.Postgres.PgTypes.Lseg
import AppFrame.Postgres.PgTypes.Box
import AppFrame.Postgres.PgTypes.Path
import AppFrame.Postgres.PgTypes.Polygon
import AppFrame.Postgres.PgTypes.Circle
import AppFrame.Postgres.PgTypes.PgLsn
import AppFrame.Postgres.PgTypes.PgSnapshot

namespace Postgres.PgTypes

instance : PgType Int2 where pgType := .int2
instance : PgType Int4 where pgType := .int4
instance : PgType Int8 where pgType := .int8
instance : PgType Float4 where pgType := .float4
instance : PgType Float8 where pgType := .float8
instance : PgType Money where pgType := .money
instance : PgType Decimal where pgType := .decimal
instance : PgType Text where pgType := .text
instance : PgType Bytea where pgType := .bytea
instance : PgType Timestamp where pgType := .timestamp
instance : PgType Timestamptz where pgType := .timestamptz
instance : PgType Date where pgType := .date
instance : PgType Time where pgType := .time
instance : PgType Timetz where pgType := .timetz
instance : PgType Interval where pgType := .interval
instance : PgType Boolean where pgType := .boolean
instance : PgType Uuid where pgType := .uuid
instance : PgType Jsonb where pgType := .jsonb
instance : PgType Json where pgType := .json
instance : PgType Inet where pgType := .inet
instance : PgType Cidr where pgType := .cidr
instance : PgType Macaddr where pgType := .macaddr
instance : PgType Macaddr8 where pgType := .macaddr8
instance : PgType Tsvector where pgType := .tsvector
instance : PgType Tsquery where pgType := .tsquery
instance : PgType Xml where pgType := .xml
instance : PgType Point where pgType := .point
instance : PgType Line where pgType := .line
instance : PgType Lseg where pgType := .lseg
instance : PgType Box where pgType := .box
instance : PgType Path where pgType := .path
instance : PgType Polygon where pgType := .polygon
instance : PgType Circle where pgType := .circle
instance : PgType PgLsn where pgType := .pgLsn
instance : PgType PgSnapshot where pgType := .pgSnapshot

end Postgres.PgTypes
