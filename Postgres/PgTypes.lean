import Postgres.PgType
import Postgres.PgTypes.Int2
import Postgres.PgTypes.Int4
import Postgres.PgTypes.Int8
import Postgres.PgTypes.Float4
import Postgres.PgTypes.Float8
import Postgres.PgTypes.Money
import Postgres.PgTypes.Decimal
import Postgres.PgTypes.Text
import Postgres.PgTypes.Bytea
import Postgres.PgTypes.Timestamp
import Postgres.PgTypes.Timestamptz
import Postgres.PgTypes.Date
import Postgres.PgTypes.Time
import Postgres.PgTypes.Timetz
import Postgres.PgTypes.Interval
import Postgres.PgTypes.Boolean
import Postgres.PgTypes.Uuid
import Postgres.PgTypes.Jsonb
import Postgres.PgTypes.Json
import Postgres.PgTypes.Inet
import Postgres.PgTypes.Cidr
import Postgres.PgTypes.Macaddr
import Postgres.PgTypes.Macaddr8
import Postgres.PgTypes.Tsvector
import Postgres.PgTypes.Tsquery
import Postgres.PgTypes.Xml
import Postgres.PgTypes.Point
import Postgres.PgTypes.Line
import Postgres.PgTypes.Lseg
import Postgres.PgTypes.Box
import Postgres.PgTypes.Path
import Postgres.PgTypes.Polygon
import Postgres.PgTypes.Circle
import Postgres.PgTypes.PgLsn
import Postgres.PgTypes.PgSnapshot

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
