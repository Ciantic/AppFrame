# PostgreSQL types, columns and table deriving

Derive the logical schema once with `DbTable`. The [PostgreSQL dialect](../AppFrame/Postgres.lean) turns that schema into PostgreSQL types and DDL. This lets you inspect the schema offline and reuse the model with [other dialects](database-design.md).

## Mapping Lean types and declaring write guards

[SqlType](../AppFrame/Sql/Type.lean) describes the logical kind and nullability of a field. `SqlTypeKind` is the shared dialect-independent vocabulary and only contains kinds that have a `SqlValue` representation; dialect-only physical types stay out of core. The [PostgreSQL codec](../AppFrame/Postgres/Codec.lean) maps each logical kind to a physical PostgreSQL SQL type string with `pgTypeSql` (for example, logical `.json` maps to physical `jsonb`, `.bytes` to `bytea`, and `.timestamp` to `timestamptz`).

- `Option α` automatically inherits `SqlType α` with `nullable := true`.
- `List α` and `Array α` map to PostgreSQL arrays (`.array (SqlType.sqlType α)`, emitted as `<elem>[]`) whenever `α` has a `SqlType` instance, and fall back to `.json` at `low` priority otherwise.
- `AppFrame.Sql.Column` ([Sql/Deriving/Column.lean](../AppFrame/Sql/Deriving/Column.lean), also included in `AppFrame.DbColumn`, which pairs single-field structs with `Transparent` and inductives/multi-field structs with `Payload`) derives `SqlType` at `low` priority by forwarding the inner field's mapping for `AppFrame.Transparent` single-field structures, mapping nullary `inductive` enums to `.text`, and mapping tagged unions or non-transparent structures (including multi-field JSON structs) to `.json`. `AppFrame.Primitives.UuidV7` uses `deriving Transparent` and defines custom `SqlType`, `ToSqlValue`, and `FromSqlValue` instances so UUIDs map to `.uuid` rather than `.text`.

To support scoped write predicates and guard-scoped foreign keys without coupling `AppFrame.Sql` to `AppFrame.UserService`, models declare their guard columns explicitly with `@[db_write_guard (col1, ...)]` (for example `@[db_write_guard (tenantId)]`, `@[db_write_guard (userId)]`, or `@[db_write_guard (tenantId, userId)]`). `deriving AppFrame.Sql.Table` records those columns on `TableSchema.writeGuards` and emits a `WriteGuards M [...]` typeclass instance that higher-level authorization layers (such as `AppFrame.UserService`) inspect.

## Binding Parameters (`ToSqlValue`) and Decoding Rows (`FromSqlValue`)

HTTP JSON payloads and PostgreSQL wire types have different requirements: a UUID or timestamp is a JSON string over HTTP, whereas PostgreSQL expects typed `uuid` or `timestamptz` binds, binary `bytea`, and exact `int2`/`int4`/`int8`/`decimal` values without manual SQL casts or JSON round-trips. The shared [SqlValue](../AppFrame/Sql/Value.lean) representation has two directional typeclasses.

- **`ToSqlValue α`** encodes Lean values into `SqlValue` for query parameters. A `CoeHead` instance lets any `ToSqlValue` value be passed directly inside parameter arrays, and `Option α` maps `none` to `.null`:
  ```lean
  let rows ← db.query
    "SELECT \"permissions\" FROM \"memberships\" WHERE \"userId\" = $1 AND \"tenantId\" = $2"
    #[userId, tenantId]
  ```
- **`FromSqlValue α`** decodes typed `SqlValue` cells returned inside `SqlRow`s via `row.get "col"` or `row.getAt idx`.

`AppFrame.Sql.Column` automatically derives both `ToSqlValue` and `FromSqlValue` ([Sql/Deriving/SqlValue.lean](../AppFrame/Sql/Deriving/SqlValue.lean)) at `low` priority: `Transparent` single-field structures forward to their inner field, nullary enums encode/decode constructor names as `.text`, and tagged unions or non-transparent structures encode/decode via `Lean.toJson`/`Lean.fromJson?` as `.json` (picking up any custom `ToJson`/`FromJson` overrides automatically). When a primitive's database representation differs from the derived default—such as `AppFrame.Primitives.UuidV7` storing a `String` in Lean but binding as `.uuid`—derive `Transparent` without `Sql.Column` (or override the `low`-priority derived instances) and define custom instances for `SqlType`, `ToSqlValue`, and `FromSqlValue`.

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
#eval Postgres.Ddl.emitSchema AppFrame.UserService.schema.tables
```

You can inspect the full generated schema from the CLI with `./schema.sh` (`lake exe example-backend --schema`), or see `UserService.schema.tables` applied directly to a database at startup in [ExampleUserService/Main.lean](../ExampleUserService/Main.lean).

## Current Limitations

- DDL emission generates idempotent `CREATE TABLE IF NOT EXISTS` and `CREATE INDEX IF NOT EXISTS` statements for bootstrapping schemas and tests. It does not compute `ALTER TABLE` schema diffs or manage versioned migrations.
