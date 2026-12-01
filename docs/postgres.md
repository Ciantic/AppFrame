# PostgreSQL Types, Columns, and Table Deriving

The `AppFrame.Postgres` library provides strongly-typed PostgreSQL column type mappings, schema definitions (`Column`, `TableSchema`), and a `deriving AppFrame.Postgres.Table` handler for domain models.

## Modules

- [AppFrame.Postgres.lean](../AppFrame.Postgres.lean) — Re-exports `PgType`, `PgTypes`, `Column`, `Table`, and `Deriving`.
- [Postgres/PgType.lean](../AppFrame/Postgres/PgType.lean) — `PgTypeKind`, `class PgType`, `Option` nullability, `class PgTenantKey`, and instances for built-in Lean types.
- [Postgres/PgTypes.lean](../AppFrame/Postgres/PgTypes.lean) & `Postgres/PgTypes/*.lean` — 35 wrapper structures in `AppFrame.Postgres.PgTypes` with `PgType` instances (excluding pseudo-types such as `serial2`/`serial4`/`serial8`).
- [Postgres/Column.lean](../AppFrame/Postgres/Column.lean) — `Column` schema structure and `Column.of`.
- [Postgres/Table.lean](../AppFrame/Postgres/Table.lean) — `TableSchema`, `ForeignKey`, `Index`, `OnDeleteAction`, `NamingStyle`, `SchemaNaming`, and `class Table`.
- [Postgres/Deriving/PgType.lean](../AppFrame/Postgres/Deriving/PgType.lean) — Derives `AppFrame.Postgres.PgType` for single-field structures.
- [Postgres/Deriving/Table.lean](../AppFrame/Postgres/Deriving/Table.lean) — Derives `AppFrame.Postgres.Table` for model structures.

## `PgTypeKind`, `PgType`, and `PgTenantKey`

- **`PgTypeKind`** is an inductive enum of the 35 base PostgreSQL types (`int2`, `int4`, `int8`, `float4`, `float8`, `money`, `decimal`, `text`, `bytea`, `timestamp`, `timestamptz`, `date`, `time`, `timetz`, `interval`, `boolean`, `uuid`, `jsonb`, `json`, `inet`, `cidr`, `macaddr`, `macaddr8`, `tsvector`, `tsquery`, `xml`, `point`, `line`, `lseg`, `box`, `path`, `polygon`, `circle`, `pgLsn`, `pgSnapshot`), with `PgTypeKind.toSql` and `ToString`.
- **`class PgType (α : Type)`** maps a Lean type to `pgType : PgTypeKind` and `nullable : Bool := false`.
  - `instance [PgType α] : PgType (Option α)` automatically marks `Option` fields as `nullable := true`.
  - Built-in instances are provided for `String`, `Bool`, `Float`, `Float32`, `Int16`, `Int32`, `Int64`, `ByteArray`, `Std.Time.Timestamp`, `Std.Time.PlainDateTime`, `Std.Time.PlainDate`, `Std.Time.PlainTime`, `Lean.Json`, `List α`, and `Array α`.
  - `AppFrame.Common.Primitive` automatically derives `AppFrame.Postgres.PgType` for single-field wrappers; `AppFrame.Common.Uuid` overrides this with `instance (priority := high)` to map to `.uuid` instead of `.text`.
- **`class PgTenantKey (α : Type) : Prop`** marks tenant identifier types (e.g. `AppFrame.UserService.TenantId`) without `AppFrame.Postgres` depending on `AppFrame.UserService`.

## Naming Configuration (`SchemaNaming`)

`SchemaNaming` controls table and column casing:
- `columnNaming : NamingStyle := .camelCase` (keeps Lean field names such as `createdAt`, `tenantId`; switchable to `.snakeCase`).
- `tableNaming : NamingStyle := .snakeCase` with `pluralizeTables : Bool := true` (`InvoiceRow` → `"invoice_rows"`, `Tenant` → `"tenants"`).

## `deriving AppFrame.Postgres.Table` Conventions

Adding `deriving AppFrame.Postgres.Table` to a model `structure` generates `instance : AppFrame.Postgres.Table <Model>` with:

1. **Primary key**:
   - If the model has an `id` field, `id` is marked `primaryKey := true` and `TableSchema.primaryKey := ["id"]` (with `defaultSql := some "uuidv7()"` when its `PgType` is `.uuid`).
   - If there is no `id` field (e.g. `AppFrame.UserService.Membership`), all non-`id` `*Id` fields form a composite primary key (`["userId", "tenantId"]`).
2. **Owner tenant & multi-tenant unique key**:
   - A field named `tenantId` or `ownerTenantId` whose type implements `PgTenantKey` is marked `isOwnerTenant := true` and sets `TableSchema.ownerTenantColumn`.
   - Other fields of a `PgTenantKey` type (e.g. a secondary `partnerTenantId`) are treated as normal foreign keys.
   - Models with both `ownerTenantColumn` and `id` receive `uniqueConstraints := [[ownerTenantCol, "id"]]`.
3. **Foreign keys & indexes**:
   - Every non-`id` field of type `{Other}Id` (or `Option {Other}Id`) adds a non-unique `Index` and a `ForeignKey` to `{other}s`.
   - If the current table has an `ownerTenantColumn` and `{Other}` has a `AppFrame.Postgres.Table` instance with an `ownerTenantColumn`, the FK is emitted as a tenant-scoped composite FK (`[tenantCol, col] → refTable [refTenantCol, "id"]`); otherwise it emits a single-column FK (`[col] → refTable ["id"]`).
4. **Automatic column defaults**:
   - `CreatedAt` / `UpdatedAt` → `defaultSql := some "now()"`
   - `Version` → `defaultSql := some "0"`
   - `List _` / `Array _` → `defaultSql := some "'[]'::jsonb"`
