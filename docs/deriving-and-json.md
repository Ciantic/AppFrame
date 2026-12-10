# Deriving and JSON Serialization

Domain primitives, value objects, and models in `AppFrame` are plain Lean 4 `structure`s and `inductive`s—there are no framework base classes or runtime reflection registries. Instead, `AppFrame` separates **wire & value semantics** from **PostgreSQL persistence** using orthogonal composite derivers:

- **`AppFrame.Payload`** ([AppFrame/Payload.lean](../AppFrame/Payload.lean)) for structures (single- or multi-field) and inductive value types (nullary enums and tagged unions) that serialize as normal JSON objects/values.
- **`AppFrame.Transparent`** ([AppFrame/Transparent.lean](../AppFrame/Transparent.lean)) for single-field wrapper types (such as `UuidV7`, `EmailAddress`, `CreatedAt`, or `*Id`) that should unwrap transparently on the wire.
- **`AppFrame.Postgres.Column`** ([Postgres/Deriving/Column.lean](../AppFrame/Postgres/Deriving/Column.lean)) and **`AppFrame.Postgres.Table`** ([Postgres/Deriving/Table.lean](../AppFrame/Postgres/Deriving/Table.lean)) for PostgreSQL column and table instances.
- **`AppFrame.DbColumn`** (single-field `structure` → `Transparent` + `Postgres.Column`; `inductive` or multi-field `structure` → `Payload` + `Postgres.Column`; for a 1-field non-transparent JSONB object, write `deriving Payload, Postgres.Column`) and **`AppFrame.DbTable`** (`Payload` + `Postgres.Table`) ([AppFrame/DbDeriving.lean](../AppFrame/DbDeriving.lean)) as shorthands for persisted types.
- **`AppFrame.Repository.DbKeys`** ([AppFrame/Repository/Keys.lean](../AppFrame/Repository/Keys.lean)) for repository models: generates the nominal `{Model}PK` / `{Model}PKV` key structures (JSON, Schema, `Keys` / `Keys.Versioned` instances) shared by insert, patch, and merge. See [inserting.md](./inserting.md).

```lean
structure EmailAddress where
  value : String
  deriving AppFrame.DbColumn

structure Tenant where
  id : TenantId
  name : String
  deriving AppFrame.DbTable
```

## Transparent Wrappers vs. Payloads

Wrapping domain concepts in single-field structures prevents mixing up IDs or raw strings in Lean, but you usually do not want JSON payloads to look like `{"id": {"value": "..."}, "email": {"value": "a@b.com"}}`.

`AppFrame.Transparent` avoids that by deriving `AppFrame.Deriving.ToJsonTransparent` and `AppFrame.Deriving.FromJsonTransparent` ([AppFrame/Deriving/JsonTransparent.lean](../AppFrame/Deriving/JsonTransparent.lean)) at `low` priority instead of Lean's default struct JSON deriver, and tagging the type with `AppFrame.IsTransparent`. A `Tenant` value serializes directly as `{"id": "...", "name": "Acme"}`, and a custom `ToJson`/`FromJson` instance (such as `Money` using `AppFrame.Json.int64AsStringToJson` / `int64AsStringFromJson?`) can override the wire format without priority conflicts.

In addition, `AppFrame.Transparent` (which only accepts single-field structures) derives:

- `Repr` and `BEq`
- `AppFrame.Schema.Schema` ([Schema/Deriving.lean](../AppFrame/Schema/Deriving.lean)), branding the inner field's schema at `low` priority
- `AppFrame.Validation.Validatable` ([AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean)), forwarded only if the inner field already has a `Validatable` instance
- `ToString`, forwarded at `low` priority only if the inner field has a `ToString` instance
- `DecidableEq` and `Hashable`, when supported by the inner field

`AppFrame.Payload` (which does not depend on `AppFrame.Postgres`) derives `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`, `AppFrame.Validation.ValidateFields` (for structures), `AppFrame.Schema.Schema` (as a named `.object`), and (when supported) `DecidableEq` and `Hashable`.

## Inductive Payloads (Enums and Tagged Unions)

`AppFrame.Payload` (and `AppFrame.DbColumn` when persisted) also works on `inductive` types, choosing sensible defaults based on whether the constructors carry payloads:

```lean
inductive InvoiceStatus where
  | draft
  | sent
  | paid
  deriving AppFrame.DbColumn

inductive PaymentMethod where
  | cash
  | bankTransfer (iban : String)
  | card (last4 : String) (brand : String)
  deriving AppFrame.DbColumn
```

- **Nullary enums** (no constructor fields) derive `AppFrame.Deriving.ToJsonTagged`/`FromJsonTagged` ([AppFrame/Deriving/JsonTagged.lean](../AppFrame/Deriving/JsonTagged.lean)) at `low` priority (serializing as constructor name strings such as `"draft"`), `Schema` as `.enum [...]` at `low` priority, plus `Repr`, `BEq`, and `DecidableEq` / `Hashable` when supported. With `DbColumn` (or `Postgres.Column`), `PgType` / `ToSqlValue` / `FromSqlValue` map to PostgreSQL `text` at `low` priority.
- **Structural inductives** (tagged unions where at least one constructor carries fields) require every branch to have either 0 fields or named fields (unnamed positional fields and fields named `kind` are rejected at compile time). They derive `ToJsonTagged`/`FromJsonTagged` at `low` priority serializing every branch as `{ "kind": "<branchName>", ... }`, `Schema` as `.discriminatedUnion "kind" [...]` at `low` priority (gracefully skipped via `tryDerive` for recursive unions or payloads without `Schema`), and `AppFrame.Validation.Validatable` at `low` priority whenever at least one constructor field is `Validatable` (reporting field paths matching the flat `{ "kind": "...", <field>: ... }` JSON layout). With `DbColumn` (or `Postgres.Column`), `PgType` / `ToSqlValue` / `FromSqlValue` map to PostgreSQL `jsonb` (via `Lean.toJson` / `Lean.fromJson?`) at `low` priority.

Because the derived Postgres and Schema instances use `low` priority, you can override any of them with a regular custom instance when a type needs a specialized column type or schema.

## Customizing Serialization

All JSON, Zod, Validation, and Postgres instances emitted by `Payload`, `Transparent`, `Postgres.Column`, and `DbColumn` use `low` priority, so a regular `instance` declaration overrides them without priority conflicts. For `jsonb`-backed types (`Payload` structs and structural inductives), `ToSqlValue` and `FromSqlValue` resolve `Lean.ToJson`/`Lean.FromJson` at the call site—so overriding `ToJson`/`FromJson` after `deriving DbColumn` automatically updates the `jsonb` SQL codec as well.

When an `inductive` uses shapes outside `JsonTagged`'s rules (such as unnamed positional fields or a field named `kind`), derive `AppFrame.Postgres.Column` directly alongside `Repr` / `BEq` and provide your own `ToJson` / `FromJson` instances:

```lean
inductive WeirdPayload where
  | pos : String → Int → WeirdPayload
  | item (kind : String)
  deriving Repr, BEq, DecidableEq, Hashable, AppFrame.Postgres.Column

instance : Lean.ToJson WeirdPayload where ...
instance : Lean.FromJson WeirdPayload where ...
```

## Graceful Skipping with `tryDerive`

Not every field supports `DecidableEq` or `Hashable`—most notably `Float`. Rather than forcing models with `Float` fields (such as `InvoicingService.Money` or `Invoice`) to drop `AppFrame.Payload` or `AppFrame.Transparent`, `AppFrame.Deriving.tryDerive` ([AppFrame/Deriving/Basic.lean](../AppFrame/Deriving/Basic.lean)) attempts `deriving instance <Class>` and snapshots/restores the compiler environment and message log if it fails. Supported instances are generated; unsupported ones are skipped without errors.

## Scalar JSON Instances

Lean 4.36.0 does not ship built-in `Lean.ToJson` / `Lean.FromJson` instances for `Int64`, `Std.Time.Timestamp`, or `Std.Time.PlainDate`. [AppFrame/Json.lean](../AppFrame/Json.lean) provides them so timestamps and dates round-trip consistently across HTTP APIs and JSONB columns:

- `Int64` serializes as a JSON number (preserving the full signed 64-bit range).
- `Std.Time.Timestamp` serializes as an ISO-8601 UTC string (`YYYY-MM-DDTHH:MM:SSZ` with optional fractional seconds).
- `Std.Time.PlainDate` serializes as an ISO-8601 calendar date string (`YYYY-MM-DD`).

## Current Simplifications

- `AppFrame.Primitives.UuidV7` wraps `String` rather than a 128-bit integer representation.
- Numeric quantities in the `InvoicingService` example (`TaxRate`, `quantity`) currently use `Float` instead of fixed-point integers, which is why those types have `Repr` and `BEq` but not `DecidableEq` or `Hashable`. (`Money` uses `Int64` minor units with `AppFrame.Json.int64AsStringToJson`/`int64AsStringFromJson?` and `SchemaExpr.int64AsString`.)
