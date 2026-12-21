# PostgreSQL types, columns and table deriving

Derive the logical schema once with `DbTable`. The [PostgreSQL dialect](../AppFrame/Postgres.lean) turns that schema into PostgreSQL types and DDL. This lets you inspect the schema offline and reuse the model with [other dialects](database-design.md).

## Mapping Lean types (`ColumnMeta` and `SqlColumn`) and declaring write guards

Database storage is split into two typeclasses in [AppFrame/Sql/Column.lean](../AppFrame/Sql/Column.lean):

- **`ColumnMeta α`** captures backend-agnostic metadata that compile-time derivers (`deriving DbTable` and `deriving DbQueryable`) inspect without depending on any concrete dialect—nullability, text/int/bool literal default compatibility, `now`/`uuidV7` defaults, and basic operator capabilities.
- **`SqlColumn (b : Backend) (α : Type)`** defines the physical storage (`ColumnStorage`: DDL type string, optional `CHECK` clause, array/JSON flags, unsupported operators) plus `encode : α → Except String SqlValue` and `decode : SqlValue → Except String α` for a specific backend `b`.

Because `SqlColumn` is indexed by `Backend`, a primitive can override PostgreSQL and SQLite storage independently with regular `instance` declarations (while `deriving DbColumn` / `AppFrame.Sql.Column` provides `low`-priority defaults for both):

```lean
structure Money where
  cents : Int64
  deriving DbColumn, BEq, Repr

instance : AppFrame.Sql.SqlColumn .postgres Money where
  storage := .ok { ddlType := "numeric(19, 2)" }
  encode m := .ok (.decimal (formatCents m.cents))
  decode
    | .decimal s | .text s => Money.mk <$> parseCents s
    | other => AppFrame.Sql.expectMismatch "decimal" other

instance : AppFrame.Sql.SqlColumn .sqlite Money where
  storage := .ok { ddlType := "INTEGER" }
  encode m := .ok (.int64 m.cents)
  decode
    | .int64 n => .ok ⟨n⟩
    | other => AppFrame.Sql.expectMismatch "int64" other
```

Default instances in [AppFrame/Postgres/Column.lean](../AppFrame/Postgres/Column.lean) map built-in types to PostgreSQL physical types (for example, `Lean.Json` to `jsonb`, `ByteArray` to `bytea`, `Std.Time.Timestamp` to `timestamptz`, and `Decimal p s` to `numeric(p, s)`).

- `Option α` automatically inherits `SqlColumn b α` with `nullable := true` and maps `none` to `.null`.
- `List α` and `Array α` map to PostgreSQL arrays (`<elem>[]`) when an array element instance is available, and fall back to `jsonb` at `low` priority otherwise.
- `AppFrame.Sql.Column` ([Sql/Deriving/Column.lean](../AppFrame/Sql/Deriving/Column.lean), also included in `AppFrame.DbColumn`, which pairs single-field structs with `Transparent` and inductives/multi-field structs with `Payload`) derives `ColumnMeta` and polymorphic `{b : Backend}` `SqlColumn b` instances at `low` priority: `AppFrame.Transparent` single-field structures forward to their inner field, nullary `inductive` enums map to `String` (text), and tagged unions or non-transparent structures (including multi-field JSON structs) map to `Lean.Json` (via `Lean.toJson`/`Lean.fromJson?`).

To support scoped write predicates and guard-scoped foreign keys without coupling `AppFrame.Sql` to `AppFrame.UserService`, models declare their guard columns explicitly with `@[db_write_guard (col1, ...)]` (for example `@[db_write_guard (tenantId)]`, `@[db_write_guard (userId)]`, or `@[db_write_guard (tenantId, userId)]`). `deriving AppFrame.Sql.Table` records those columns on `TableSchema.writeGuards` and emits a `WriteGuards M [...]` typeclass instance that higher-level authorization layers (such as `AppFrame.UserService`) inspect.

## Binding Parameters and Decoding Rows

HTTP JSON payloads and PostgreSQL wire types have different requirements: a UUID or timestamp is a JSON string over HTTP, whereas PostgreSQL expects typed `uuid` or `timestamptz` binds, binary `bytea`, and exact `int2`/`int4`/`int8`/`decimal` values without manual SQL casts or JSON round-trips.

- Encode explicit parameters for raw SQL using `SqlColumn.encode (b := .postgres)` (or direct `SqlValue` constructors such as `.uuid`, `.text`, `.int32`):
  ```lean
  let rows ← db.query
    "SELECT \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = $2"
    #[.uuid userId.value.value, .uuid tenantId.value.value]
  ```
- Decode typed `SqlValue` cells returned inside `SqlRow`s using `SqlRow.get .postgres row "col"` or `SqlRow.getAt .postgres row idx` (which delegate to `SqlColumn.decode`).

See [AppFrameTests/SqlColumnOverride.lean](../AppFrameTests/SqlColumnOverride.lean) for a runnable end-to-end example testing independent PostgreSQL (`numeric(19, 2)`) and SQLite (`INTEGER`) overrides across DDL, insert, query/filter, patch, merge, and delete.

## Conventions in `deriving AppFrame.Sql.Table`

Adding `deriving AppFrame.Sql.Table` ([AppFrame/Sql/Deriving/Table.lean](../AppFrame/Sql/Deriving/Table.lean)) generates `instance : AppFrame.Sql.Table <Model>` using the following conventions:

1. **Primary keys**: If the structure has an `id` field, it becomes the single-column primary key (inheriting `@[db_default uuidV7]` when its underlying type is `Primitives.UuidV7` — rendered as `DEFAULT uuidv7()` on PostgreSQL — unless overridden or unset with `@[db_default (id := none)]`). If there is no `id` field—as in `AppFrame.UserService.Membership`—all non-`id` `*Id` fields form a composite primary key (`["userId", "tenantId"]`). When the primary-key columns do not follow either convention, declare them explicitly with `@[db_primary_key (...)]`:
   ```lean
   @[db_primary_key (language, key)]
   public structure Translation where
     language : Primitives.LanguageCode
     key : String
     value : String
     deriving DbTable, DbKeys, DbInsertable
   ```
   The attribute is shared with `deriving DbKeys` / `deriving DbInsertable` (see [inserting.md](./inserting.md)), so the table DDL, the generated `Translation.PK`, and `Translation.Insert` all agree on `PRIMARY KEY ("language", "key")`.
2. **Write guards and relation-driven foreign keys**: Fields declared in `@[db_write_guard (...)]` populate `TableSchema.writeGuards` and, when the table has an `id` primary key and non-PK write guards, add a composite `UNIQUE (wg1, ..., id)` constraint. Foreign keys and their indexes are driven explicitly by `@[db_relation]` definitions ([AppFrame/Relations/Core.lean](../AppFrame/Relations/Core.lean)) rather than inferred from `*Id` field names:
   - Declare `AppFrame.Relations.Relation Src Dst` values with `@[db_relation, expose]` and `foreignKey := some { ... }` (`ForeignKeyConfig` supports `onDelete`, `name`, `index := true`, and `guardScoped := true`), then place `deriving instance DbTable ... for Src` after the relations so `DbTable` sees them.
   - Use `rel.inverse (name := "...") (cardinality := .many)` for reverse navigation edges (which automatically clears `foreignKey := none`).
   - At compile time, `@[db_relation]` checks that `joinColumns` reference real fields on `Src` and `Dst` with definitionally equal unwrapped types, that `cardinality` matches local nullability (`.one` vs `.optionalOne`), and that `DbTable` has not already been derived for `Src`. `deriving DbTable` then verifies that `Dst` has a derived `Table`, that `refColumns` match `Dst`'s primary key or a unique constraint, and that when `Src` and `Dst` share write-guard columns, the foreign key includes `(wg, wg)` in `joinColumns` unless `guardScoped := false`.
   - When `index := true` (the default), `DbTable` emits an index on `fk.columns` unless it is already covered by a prefix of the table's primary key, unique constraints, or an earlier index. Non-PK `*Id` columns without a `@[db_relation]` foreign key are allowed and emit no foreign key.
3. **Automatic defaults**: `Primitives.UuidV7` declares `@[db_default uuidV7]` (propagated through single-field `*Id` wrappers on non-foreign-key columns), `CreatedAt` and `UpdatedAt` declare `@[db_default now]`, `Version` declares `@[db_default literal 0]`, and `List _` / `Array _` columns default to empty collections (`'{}'::<elem>[]` / `'[]'::jsonb` on PostgreSQL, `'[]'` on SQLite). Foreign-key columns (from `@[db_relation]` or non-`id` `*Id` columns) never inherit type-level `@[db_default]` defaults, and any column can override or unset its default with `@[db_default (field := literal "...")]`, `@[db_default (field := app myGen)]`, `@[db_default (field := byBackend (...))]`, or `@[db_default (field := none)]`. See [Using SQLite](sqlite.md) for details on semantic defaults.
4. **Naming (`SchemaNaming`)**: By default, columns keep their Lean `camelCase` names (`"createdAt"`, `"tenantId"`) and table names are pluralized `snake_case` (`InvoiceRow` → `"invoice_rows"`, `Tenant` → `"tenants"`).

## Emitting DDL

[AppFrame/Postgres/Ddl.lean](../AppFrame/Postgres/Ddl.lean) turns `TableSchema` values into SQL strings (`emitCreateTable`, `emitSchema`, `emitSchemaStatements`):

```lean
open AppFrame

-- Inspect DDL for UserService tables
#eval Postgres.Ddl.emitSchema (AppFrame.UserService.schema .postgres).tables
```

You can inspect the full generated schema from the CLI with `./schema.sh` (`lake exe example-backend --schema`), or see `(UserService.schema .postgres).tables` applied directly to a database at startup in [ExampleUserService/Main.lean](../ExampleUserService/Main.lean).

## Current Limitations

- DDL emission generates idempotent `CREATE TABLE IF NOT EXISTS` and `CREATE INDEX IF NOT EXISTS` statements for bootstrapping schemas and tests. It does not compute `ALTER TABLE` schema diffs or manage versioned migrations.
