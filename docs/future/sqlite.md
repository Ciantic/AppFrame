# SQLite alongside PostgreSQL

**Implementation plan.** Derive a model once. Choose a database when compiling a query, a write or a schema. Keep one `SQLx.Db` handle type so the same route definition can be configured for either pool and can participate in a [transactional batch](../transactional-batching.md).

Consider a model with a generated UUID, an optional note with a default, and a version. The caller needs to know whether it may omit the ID, whether a missing note differs from an explicit null, and whether a stale update rolls back the batch. Those decisions belong to the shared repository. PostgreSQL can execute the batch with typed array parameters and `unnest`. SQLite can execute one prepared statement per item inside a single transaction. Both paths should satisfy the same tests.

**Each backend owns its entire SQL builder.** The shared repository describes what an operation means. `AppFrame/Postgres/` and `AppFrame/Sqlite/` independently decide how many statements to emit, how to build each statement and how to decode its results.

Start with [the module layout](#module-layout-and-public-entry-points) and [the implementation sequence](#implementation-sequence-and-acceptance-tests). For defaults, see [the annotation](#one-db_default-for-both-databases), [application generators](#when-the-application-generates-the-value) and [the execution order](#execute-defaults-in-a-fixed-order).

## Where to draw the boundaries

| Proposed owner | Responsibilities |
| --- | --- |
| `AppFrame.Sql` | Logical column types, values, rows, tables, keys, write guards, defaults and shared deriving metadata |
| `AppFrame.Repository` | Model-specific payloads, validation, authorization contracts, query graph, projections, write intent and result handling |
| `AppFrame.Postgres` and `AppFrame.Sqlite` | Each owns its physical types, DDL, complete SQL generation, parameter encoding, result conversion and write strategies |
| `AppFrame.SQLx` and the Rust bridge | Backend selection, pool and transaction lifetime, execution, savepoints and structured driver errors |

Keep [`AppFrame.Schema`](../zod.md) focused on JSON and SDK types. A UUID, a timestamp and ordinary text can all travel as JSON strings while requiring different database operations.

Use a small explicit `Backend` choice and a target record with capabilities and limits. Pass that target to pure planners for offline inspection. The `db.queryModels` and `db.insert` conveniences take it from the handle. Tag compiled plans with their target and reject incompatible plans before sending SQL. Keep the low-level `db.query` escape hatch explicitly dialect-specific.

Use the current `Query M`, `Table M` and `Queryable M` shapes without a backend type parameter. A parameter on `Db` would propagate into every route, `FromState`, `SetState` and the exact-type check in [Batching.lean](../../AppFrame/Batching.lean). A parameter on `Queryable` would also reach the type-erased [query graph](../../AppFrame/Repository/Queryable/Graph.lean). Use a single dispatcher in the planning layer. Backend renderers import the shared operation types. Only the dispatcher needs to import both renderers.

### Keep SQL construction inside each backend

The dispatcher passes a complete, validated operation to one backend. For example, the shared filter tree can say that two conditions must both hold. Each backend renders the conditions, chooses the parentheses, joins them with `" AND "` and assigns its own bind positions. Even this separator belongs in each backend. Identical SQL in the two implementations is intentional so either builder can evolve independently.

- `AppFrame/Sql/` and `AppFrame/Repository/` can share logical operators, column names, values, join keys, ordering requirements and validation. They must never assemble SQL or provide SQL fragments, keyword constants or rendering helpers.
- `AppFrame/Postgres/` and `AppFrame/Sqlite/` each implement identifier quoting, placeholders, predicate composition, clause ordering, pagination, includes, writes, diagnostic queries and DDL. Helpers can be reused within their own backend. Neither builder imports the other.
- The executor receives complete statements and their parameters. It can run a plan and collect rows without appending clauses or rewriting placeholders.

Test the same operation against both engines for behavior. Keep the expected SQL and bind order in separate backend tests so each implementation can change independently.

For example, the proposed API would let a test compare both plans without opening either database.

```lean
let pgPlan ← q.planModels (target := .postgres)
let sqlitePlan ← q.planModels (target := .sqlite)
```

In a handler, `db.queryModels q` would still suffice. To keep model imports light, split the current [repository re-exports](../../AppFrame/Repository/Queryable.lean) into contracts and deriving on one side and planning on the other. Move the direct rendering calls out of projection helpers so the dispatcher can depend on the projection contracts. Have [AppFrame.lean](../../AppFrame.lean) re-export the shared model layer and let applications import planning and execution separately.

### Module layout and public entry points

Use the following import order. Each layer may import the contracts above it. Keep the two implementations independent and use explicit visibility on declarations.

1. `AppFrame/Sql/` contains `Type`, `Value`, `Default`, `Table`, `Attributes`, `Deriving` and `Target`. Move the column and table deriving handlers here, including the persistent extensions. Keep `Relations.Core` below the SQL layer. Move [`OnDeleteAction.toSql`](../../AppFrame/Relations/Core.lean) and [`OrderDir.toSql`](../../AppFrame/Repository/Queryable/Core.lean) into each backend, leaving logical enums and wire names in core.
2. `AppFrame/Repository/` contains the five operation contracts, derivation, JSON, validation, projection and result handling. Move `checkBatchPreconditions` from each `Sql.lean` into that operation's core. Add `Repository/Plan.lean` for statement descriptions, child factories and execution steps. The model entry point `import AppFrame` ends here.
3. `AppFrame/Postgres/` and `AppFrame/Sqlite/` each own `Ddl`, `Codec`, `Defaults`, `Select`, `Insert`, `Patch`, `Delete`, `Merge` and `Transaction` modules. Move the PostgreSQL parts of `Repository/*/Sql.lean` into these operation modules. Move subquery SQL normalization out of [Queryable/Attributes.lean](../../AppFrame/Repository/Queryable/Attributes.lean) to the selected backend. Keep attribute syntax and duplicate checks shared.
4. `AppFrame/Planning.lean` imports both compiler entry points. Expose `emitSchemaStatements`, `Query.planModels`, `Query.planProjections`, `Query.planInto` and the existing write planner names, including returning variants, with a required named `target` argument. Route all target selection through this layer. Schemas return `Except PlanError (List String)`. Preserve operation-specific errors with a case wrapping `PlanError`.
5. `AppFrame/SQLx/Core.lean` owns the handle and driver execution. `Repository/*/SQLx.lean` imports planning and execution. `Repository/*/Api.lean` composes these with authorization. Keep `Api`, `State` and the SDK emitters independent of the drivers. Register `AppFrame.Sql`, `AppFrame.Sqlite` and `AppFrame.Planning` in [lakefile.lean](../../lakefile.lean) alongside `AppFrame.Postgres`.

Use `Backend.postgres` and `Backend.sqlite`. Give `Target` named presets `.postgres` and `.sqlite` with bind budgets of 65,535 and 999 respectively. The SQLite budget is an intentionally conservative framework limit. Allow a smaller budget in tests. Capabilities are fixed by the backend for this release. Fail on backend mismatch or a plan that exceeds the executing handle's budget before invoking a generator or issuing a statement.

### What crosses the boundary

The dispatcher receives an operation-specific description. For selects this is the validated `QuerySource`, columns, `RawQuery`, hidden join columns and limits. For writes it is the table, operation, requested return shape and an ordered array of rows. Each row retains the input ordinal, key, guards, expected version and cells. Use separate cases for an omitted guard, a null guard and a supplied guard. Convert input fields to logical values once. Keep all identifiers unquoted at this point.

| Plan component | Contract |
| --- | --- |
| `Statement` | Complete SQL, ordered bind descriptions and expected result columns. Each result column carries alias, logical kind and nullability. |
| `Bind` | Either a typed constant, a reference to a generated slot or a backend binder over slots and constants. Keep array packing in `Postgres/`. |
| `ChildTemplate` | A description for inspection and a pure function from distinct key tuples to `Except PlanError (Array Statement)`. |
| `WritePlan α` | Target, generation slots, ordered steps, expected result count, decoding and input-order reconstruction. Preserve the operation-specific plan names as wrappers. |

Use three write step forms. A statement returns rows, a conditional step runs its second statement only when the first returned no rows, and a diagnostic factory takes missing input ordinals and produces scoped lookup statements. Attach the merge action to each SQLite branch. The executor follows the steps without choosing a dialect. Keep `map` and the functor laws by mapping only the final successful result. Replace single-statement inspection assumptions with `statements` and `format` that show conditional steps and unresolved slots. Build diagnostics only when needed.

## Derive one contract

[DbDeriving.lean](../../AppFrame/DbDeriving.lean) already gives application authors the right entry points. Keep `DbTable`, `DbColumn`, `DbKeys` and the repository derivers. Move `Table`, `TableSchema`, `ColumnDef`, `WriteGuards`, `SqlRow`, `SqlValue`, `ToSqlValue` and `FromSqlValue` under `AppFrame.Sql`. Replace `PgType α` with `SqlType α` returning a logical kind and nullability. Keep `PgTypeKind` and `toPgArrayLiteral` inside PostgreSQL.

Logical kinds should describe the Lean value, including integer width, decimal precision and scale, instant versus local time, and collection element type. A collection stored in a column, a list of filter arguments and a column of batched write values are three different things. Only the first is a collection in the model. Let the PostgreSQL renderer choose array binds for the other two. Preserve the distinction between typed collections and the JSON fallback in [SqlValue.lean](../../AppFrame/Postgres/SqlValue.lean).

Extract one compile-time field analysis from [table deriving](../../AppFrame/Postgres/Deriving/Table.lean) and the repository derivers. Compute naming, key membership, guard and foreign-key membership, version and timestamp roles, nullability and default policy in one place. Keep persistent table metadata for cross-module foreign-key checks. Update the quoted `AppFrame.Postgres.Table` lookup in [Relations/Attributes.lean](../../AppFrame/Relations/Attributes.lean) too. Otherwise the check for relations declared too late would silently stop working.

### One `db_default` for both databases

Keep one attribute on column types and table fields. The derivers must know whether a caller can omit a value before the application opens a database. The selected backend decides how to supply that value. All Lean examples here describe the target API.

```lean
public structure OrderId where
  value : AppFrame.Primitives.UuidV7
  deriving DbColumn

@[db_default (status := literal "draft", createdAt := now)]
public structure Order where
  id : OrderId
  status : String
  createdAt : Std.Time.Timestamp
  deriving DbTable, DbKeys, DbInsertable
```

`OrderId` inherits `@[db_default uuidV7]` from `UuidV7`. The author supplies the text `draft` without SQL quotes. Each backend emits its own literal. Use these exact rules for the first release.

| Default | PostgreSQL | SQLite |
| --- | --- | --- |
| `literal "draft"`, `literal 0`, `literal true` | Database literal of the mapped type | Database literal of the mapped type, with booleans stored as 0 or 1 |
| `now` on an instant | Database expression `now()` | Bind the outer transaction's timestamp as epoch microseconds |
| `uuidV7` on a UUID | Database expression `uuidv7()` | Bind a new application-generated UUIDv7 per omitted cell |
| `app f` | Bind the result of Lean action `f` | Bind the result of Lean action `f` |
| `byBackend (…)` | Resolve the `postgres` branch | Resolve the `sqlite` branch |

Support text, signed integer and boolean literals only. Check the logical kind and integer width during derivation. Use `byBackend` for other database expressions. An application-generated value has **no DDL default**. Preserve column type, nullability and constraints. A direct SQL writer must supply its own value for a required column. For a nullable column, direct omission yields SQL null. Reject [`ON DELETE SET DEFAULT`](https://www.sqlite.org/foreignkeys.html#fk_actions) if any affected column requires application generation. The database cannot invoke Lean while cascading a delete.

#### When the SQL differs

Use named alternatives. An omitted `settings` field below should start with the JSON object `{"attempts": 0}`.

```lean
@[db_default (settings := byBackend (
  postgres := sql "jsonb_build_object('attempts', 0)",
  sqlite := sql "json_object('attempts', 0)"))]
public structure Job where
  id : Int64
  settings : Option Lean.Json
  deriving DbTable, DbKeys, DbInsertable
```

The author supplies only the expression. `Postgres/` builds its column definition using [PostgreSQL’s JSON constructor](https://www.postgresql.org/docs/current/functions-json.html). `Sqlite/` supplies the parentheses required for a [SQLite default expression](https://www.sqlite.org/lang_createtable.html#the_default_clause).

```sql
-- PostgreSQL
"settings" jsonb DEFAULT jsonb_build_object('attempts', 0)

-- SQLite
"settings" TEXT DEFAULT (json_object('attempts', 0))
```

Different values are allowed too, for example `byBackend (postgres := literal 10, sqlite := literal 3)`. Restrict `sql` to trusted string literals inside named branches. No parameters or user input. Test the DDL and a real insert against each engine. Lean cannot verify raw SQL syntax or result type.

#### When the application generates the value

Use `app` followed by a declaration name. This example samples a separate wall-clock time per row for an ordinary column. Use `now` instead when all writes in the transaction must share a timestamp.

```lean
public def sampleReceiptTime : IO Std.Time.Timestamp :=
  Std.Time.Timestamp.now

@[db_default (
  receivedAt := byBackend (
    postgres := sql "clock_timestamp()",
    sqlite := app sampleReceiptTime),
  sampledAt := app sampleReceiptTime)]
public structure Receipt where
  id : Int64
  receivedAt : Std.Time.Timestamp
  sampledAt : Std.Time.Timestamp
  deriving DbTable, DbKeys, DbInsertable
```

On PostgreSQL only `receivedAt` has a DDL default. On SQLite neither column has one. If both fields are absent on a SQLite insert, call `sampleReceiptTime` twice. If both are supplied, call it zero times. Separate calls may return the same timestamp.

**Generator contract.** Require a closed, monomorphic, argument-free declaration of type `IO α` visible when the attribute is elaborated. For a field of type `Option α`, require `IO α`. Returning null is an error. For a field override on a nominal ID, require the nominal type. An inherited generator returns the type on which it was declared. Rebuild the transparent wrappers encountered during lookup before validating and encoding the column value. Resolve the name once in the declaring module. A generator exported through a type default must be accessible to importing modules.

When the generator returns a newly defined type, declare the type first, define the action, then attach the attribute before deriving any tables that use it.

```lean
public structure ReceivedAt where
  value : Std.Time.Timestamp
  deriving DbColumn

public def sampleReceivedAt : IO ReceivedAt := do
  return ⟨← Std.Time.Timestamp.now⟩

attribute [db_default app sampleReceivedAt] ReceivedAt
```

Custom actions run once per missing cell per execution. Only the built-in transaction clock is shared. For a single value shared by a batch, compute it in the handler and pass it explicitly. There is no per-statement scope because the two backends can issue different numbers of statements. Do not pass `Db`, request state or sibling fields into generators. Compute values that affect authorization or cross-field validation before calling the repository. Generators may sample time or randomness. Avoid external writes and sequence reservations because a failed transaction cannot undo them.

#### Metadata and elaboration

Put data-only descriptors in `AppFrame/Sql/Default.lean`. Use an optional `DefaultSpec` on `ColumnDef` and reference that column from the insert, patch and merge specs. Use the same descriptor for schema emission and planning. Do not store closures in the persistent environment or in metadata that derives `BEq` or `Repr`.

```lean
public inductive DefaultValue where
  | text (value : String)
  | integer (value : Int)
  | boolean (value : Bool)
  | now
  | uuidV7
  | app (decl : Lean.Name)
  deriving Repr, BEq

public inductive DefaultBranch where
  | value (source : DefaultValue)
  | sql (expression : String)
  deriving Repr, BEq

public inductive DefaultSpec where
  | common (source : DefaultValue)
  | byBackend (postgres sqlite : Option DefaultBranch)
  deriving Repr, BEq
```

1. Replace the string payloads in [the attribute registry](../../AppFrame/Postgres/Attributes.lean). A type uses `@[db_default <spec>]`. A table uses `@[db_default (field := <spec>, …)]`. Distinguish an unspecified field, explicit removal with `none`, and a replacement spec. Reject duplicate fields or branches, unknown engines, empty branch lists, nested `byBackend`, blank SQL, bare SQL strings and `none` inside a branch.
2. A field assignment replaces the whole inherited spec. Otherwise suppress inheritance for foreign keys, then follow transparent wrappers from the outside inward. Stop at the first declared default. Detect cycles. Use `@[db_default (id := none)]` to clear inheritance. A Lean field initializer applies when there is no database or application default and the field is eligible for a Lean initializer.
3. Derive a separate runtime resolver on `Table M` keyed by field and backend. Generate direct Lean calls to the resolved names with their type checks. Have `Insertable`, `Patchable` and `Mergeable` carry this resolver alongside their existing `table` fields. Its type is `Backend → Nat → Option (IO SqlValue)`, where the natural number is the column ordinal. It supplies user-declared `app` actions only. The runtime supplies the built-in clock and UUID sources. Never look up or evaluate a declaration by name at request time. For a mismatch between descriptor and resolver, fail planning with the model, field and target.
4. A single named branch is legal for a single-engine model. Before DDL, route registration or direct write planning, reject a missing implementation for the chosen target, even when every input happens to supply the value. Report, for example, `Job.settings has no SQLite default`. Never fall back to another engine's branch.
5. Declare `uuidV7` on `UuidV7`, `now` on `CreatedAt` and `UpdatedAt`, and `literal 0` on `Version`. Require a zero initial version. Reject explicit defaults on write guards and generated SQL columns. Guard values come from the authorized input. Suppress inherited defaults on guards. Clearing `UpdatedAt` disables automatic stamping and makes the ordinary insert rules apply. Remove the hard-coded clock fallbacks in both derive and render code.

#### Decide which cells need values

Keep [`Present`](../../AppFrame/Repository/Present.lean) through validation and planning. For a defaulted nullable field such as `Job.Insert.settings : Present (Option Lean.Json)`, omission requests the default and explicit null binds SQL null. For a defaulted non-nullable insert or merge value, `decodeDefaultableField` treats JSON null as omission. An explicit value always wins wherever the operation permits assignment. Keep these rules identical in Lean, JSON and the SDK.

| Operation | Omitted input |
| --- | --- |
| Insert | Resolve every eligible default, including generated primary keys. Supply the initial version through DDL. |
| Patch | Leave ordinary absent cells alone. Stamp an omitted `UpdatedAt` if enabled. Reject an empty patch before adding the stamp. |
| Versioned merge with no version | Prepare only insert defaults. The key must already be supplied. |
| Versioned merge with a version | Prepare only update stamps. Preserve omitted defaulted values and `CreatedAt`. Never insert. |
| Unversioned merge | Prepare insert candidates and update stamps once. Only the chosen branch consumes them. Preserve `CreatedAt` on update. |
| Delete, reads, diagnostics and plan inspection | Never invoke generators. |

A merge can need an insert candidate before the database knows whether a key exists. **Generate application candidates eagerly** on both engines. An unversioned merge that updates an existing row may discard a generated insert value. A failing candidate fails the whole operation even if the eventual branch would have discarded it. This keeps PostgreSQL’s single-statement merge and avoids an extra existence query. Keep the original presence mask separate from generated candidates so an omitted defaulted field never overwrites an existing value on update.

#### Execute defaults in a fixed order

1. HTTP handlers decode, validate and check batch preconditions, then run the route's [authorization](../../AppFrame/Repository/Authorization.lean). Pass only the authorized items to the planner. Direct repository calls perform structural checks and leave request authorization to their caller. A request rejected by validation, authorization or preconditions must invoke zero generators.
2. Compile the target plan without IO. Assign one slot per required application cell keyed by input row index and column ordinal. Reuse that slot across conditional branches. Show slot names in plan output. Do not sample time, allocate IDs or run user actions during planning, schema generation, SDK generation or formatting.
3. Enter [`Db.withTxIf`](../../AppFrame/SQLx/Core.lean) once for the repository batch. Record a UTC timestamp immediately after the outer transaction begins. Store it on the transactional handle and carry it into every nested savepoint, including [HTTP batch entries](../../AppFrame/Batching.lean). If acquiring the clock fails, roll back. A pool handle never caches transaction time.
4. Allocate fresh slot storage for this execution. Fill slots sequentially in input order, then model field order, before issuing any write. For SQLite UUIDs provide `IO UuidV7` in the runtime’s generation context through a small Rust binding to [`Uuid::now_v7`](https://docs.rs/uuid/latest/uuid/struct.Uuid.html#method.now_v7) with the `uuid` crate’s `v7` feature. Use the field’s `Validatable` instance when available and encode its normalized value through `ToSqlValue`. Check kind, non-nullness and range. Do not re-run request authorization on a generated value.
5. Stop on the first generator exception or invalid output. Return a typed `defaultGenerationFailed` with model, field and zero-based row index in the internal error. Roll back the operation’s transaction or savepoint and return a sanitized HTTP 500. Keep generated values and exception text out of the client response. Treat a database uniqueness violation on a generated key as a conflict, just as for a supplied key. The outer batch applies its normal failure policy. Never automatically retry a generator.
6. Hand the filled slots to the backend’s binder. PostgreSQL packs values into typed arrays **after** filling slots, retaining masks for mixed presence. SQLite binds individual scalars. A database default stays a database expression or omitted column. Decode `RETURNING` inside the transaction and commit only after the whole result validates. A second execution of the same plan gets fresh slots, including after a rollback.

#### Worked batch

Consider three `Receipt` inserts with IDs 1, 2 and 3. Only the second supplies `sampledAt`. All omit `receivedAt`.

- On PostgreSQL, omit `receivedAt` from the insert columns. The database supplies it for all three rows. The binder builds one typed `sampledAt` array from the first slot, the supplied value and the last slot. There are two Lean action calls.
- On SQLite, bind both timestamps for every row. The slots, in order, are `(0, receivedAt)`, `(0, sampledAt)`, `(1, receivedAt)`, `(2, receivedAt)` and `(2, sampledAt)`. There are five calls and three statements in one transaction. If the third call fails, neither of the last two actions runs and no insert reaches SQLite.

### Other annotations

Keep `db_primary_key`, `db_write_guard`, `db_relation`, `db_order` and `db_query_ops` shared. Use named SQL variants for subqueries.

```lean
@[db_subquery (
  postgres := "SELECT COUNT(*)::bigint AS n FROM orders",
  sqlite := "SELECT COUNT(*) AS n FROM orders")]
```

Keep application-supplied SQL opaque to shared code. Each backend selects and embeds its own variant of a subquery, raw default, generated expression or partial index predicate. Validate required variants and result columns for the selected target. Keep PostgreSQL namespaces and row-level security in backend options. Reject unsupported requirements during schema validation, especially row-level security. Never silently drop a protection.

## Carry column types through execution

The [`FromSqlValue UuidV7` instance](../../AppFrame/Primitives/UuidV7.lean) expects a UUID value. A SQLite `TEXT` result alone cannot tell the decoder whether it represents a UUID, local date, JSON object or string. Returning `.text` for all four would break derived row decoding and potentially join-key comparisons.

Give each rendered statement typed binds and a result description listing the expected aliases, logical types and nullability. Pass the statement through [`RowFetcher`](../../AppFrame/Repository/Queryable/Projection.lean), including hidden join columns, projections, diagnostic queries and `RETURNING`. Normalize SQLite storage values before calling the shared decoders. Expose `Db.queryTyped` for raw callers that supply a result description. Check output aliases and reject missing, duplicate or mismatched fields. Use `Db.query` for native storage values.

For SQLite, start with [`STRICT` tables](https://www.sqlite.org/stricttables.html) and the following policies.

- Use integers for signed integers and booleans. Check ranges and restrict booleans to 0 and 1. Use `INT PRIMARY KEY` for ordinary integer keys to avoid implicit rowid generation. Use `REAL` for floats and `BLOB` for bytes.
- Store UUIDs as canonical lowercase text and instants as signed UTC epoch microseconds. Floor nanoseconds to microseconds before checking signed 64-bit bounds, including pre-epoch values. Reject overflow. Store local dates, times and datetimes as fixed-width ISO text in separate logical kinds, with six fractional digits for times and no offset. Generate omitted UUIDv7s in the application for SQLite and bind a consistent clock value for the transaction. PostgreSQL uses `uuidv7()` and `now()`. Document that direct SQLite inserts must supply application-generated values.
- Store JSON and one-dimensional typed collections as compact JSON text. Add `json_valid` checks and require arrays for collections. Allow SQL null explicitly on nullable columns, for example `CHECK (settings IS NULL OR json_valid(settings))`. Reconstruct elements using the declared element kind, including empty arrays and nullable elements. Initially allow text, UUID, boolean and signed integer elements, including transparent wrappers such as `Permission`. Reject nested typed collections and unsupported element kinds at target validation. Distinguish JSON text `null` from SQL null.
- Encode `Decimal p s` as a checked scaled integer where the entire domain fits (`p ≤ 18` for valid scales). Reject wider decimals initially. Sorting decimal strings or rounding through floating point would change query results.

Probe [JSON support](https://sqlite.org/json1.html) in the linked engine at startup. Emit table constraints, guard-scoped foreign keys and indexes from the shared schema. Represent an unqualified table with no schema name. PostgreSQL supplies its own default namespace. Reject explicit namespaces, PostgreSQL-only types such as intervals, and row-level security on SQLite.

## Compile reads for the selected target

[Query deriving](../../AppFrame/Repository/Queryable/Deriving.lean) currently inspects `PgTypeKind` constructors to validate operator choices. Check logical types there. Check backend support separately when building a router or SDK and again for ad hoc queries. [Query routes](../../AppFrame/Repository/Queryable/Api.lean) construct their schema before the request supplies a `Db`. Fail registration with a model, field and operator if an advertised operation is unsupported, including on reachable include targets. This keeps the typed builder, JSON validation and SDK consistent.

- Scalar `any` and `notAny` can use parameterized `IN` and `NOT IN` on SQLite. Retain the nonempty list and null-element checks. Count static filters and pagination against the [bind limit](https://sqlite.org/limits.html). Reject oversized root filters before execution. Splitting a paginated root query can change its answer.
- Use [`ASC NULLS LAST` and `DESC NULLS FIRST`](https://www.sqlite.org/lang_select.html#orderby) in SQLite, append missing primary-key tiebreakers and use `LIMIT -1` for offset without a limit. Keep the database’s native text ordering. Do not promise identical locale-dependent order.
- Implement `iLike` with PostgreSQL `ILIKE` and SQLite [`LIKE`](https://sqlite.org/lang_expr.html#like) with an explicit backslash escape. Guarantee case folding for ASCII on SQLite only. Document this on the UserService query routes and test `A/a` and `Ä/ä`. Reject the case-sensitive pattern operator `like` on SQLite. Implement literal `contains` with `instr` and prefix and suffix with `substr` and binary comparison. Treat the empty string as matching every non-null text value. Test literal `%`, `_` and backslash.
- Support scalar comparisons and ranges where allowed by the logical kind. SQLite allows only `isNull` on nullable JSON and collection fields. Reject their sorting, equality, membership, containment and overlap operations. Reject other unsupported operators before execution, including for direct `Query M` calls.

### Includes need a different plan shape

[`PlannedChildSql.bindParams`](../../AppFrame/Repository/Queryable/Sql.lean) binds one array per join column. That lets PostgreSQL know the SQL before it knows the number of parents. SQLite needs the parent count to construct scalar placeholders. Let the selected backend compile a validated child query into a template that produces **zero or more statements** once the distinct parent keys are known. Show the template during offline inspection. Both [graph includes](../../AppFrame/Repository/Queryable/QueryPlan.lean) and [typed projections](../../AppFrame/Repository/Queryable/Projection.lean) can invoke the backend’s template without building SQL.

For a two-column join, two parent rows produce this SQLite predicate.

```sql
WHERE ("tenantId", "orderId") IN (VALUES (?, ?), (?, ?))
```

Keep each tuple intact. Separate `IN` lists can combine one tenant with another tenant's order. Skip null keys, deduplicate complete tuples and chunk by `floor((bindLimit - staticBindCount) / keyWidth)`. Fail if one tuple cannot fit. Both backends must apply the limit independently to each parent. Each can emit its own `ROW_NUMBER() OVER (PARTITION BY …)` expression.

## Compile writes as atomic batches

The current [insert](../../AppFrame/Repository/Insertable/Sql.lean), [patch](../../AppFrame/Repository/Patchable/Sql.lean), [delete](../../AppFrame/Repository/Deleteable/Sql.lean) and [merge](../../AppFrame/Repository/Mergeable/Sql.lean) plans each hold one main statement. Extract shared batch validation and row encoding before choosing the strategy. Keep the encoded rows, omitted versus explicit-null cells, keys, guard values, versions and requested return columns available to both renderers.

Preserve PostgreSQL's set-based plans. For SQLite, begin with a sequence of prepared single-row writes inside **one** `withTxIf` for the batch. Roll back on any failed item, constraint, unexpected row count or decode error. Keep operation-specific diagnostic and conditional steps explicit so plans remain inspectable.

- **Insert** only supplied columns plus application-generated values. Use `DEFAULT VALUES` when none remain. One result per statement preserves input order even for generated keys. SQLite gives [no multi-row `RETURNING` order guarantee](https://www.sqlite.org/lang_returning.html#limitations_and_caveats).
- **Patch and delete** can share a single-row predicate builder within `Sqlite/`. Include the key, each supplied guard and the expected version. Use `IS NULL` for explicit null and equality for supplied non-null values. Leave an omitted optional guard out of both the write and its diagnostic. Preserve the route’s authorization check for unscoped writes. Increment the version on patch. Diagnose misses using the same scoped identity without the version. An inaccessible row stays `notFound`. A visible row with a stale version yields `versionConflict`. Collect all missed input ordinals. If any scoped identity still exists for a missed versioned item, report `versionConflict` for the failed batch. Otherwise report `notFound`. Never broaden a diagnostic by dropping a supplied guard.
- **Merge** should come last. PostgreSQL supplies `merge_action()` and conditional branches. SQLite must produce the action itself. Under an outer write transaction, use a guarded update for a supplied version and never insert on a miss. For a versioned item without a version, attempt an insert with `ON CONFLICT (<primary key>) DO NOTHING RETURNING …`. On a primary-key collision, use the scoped diagnostic to distinguish a visible conflict from an inaccessible row. For unversioned items, try a guarded update then the same insert on a miss. Report the branch that returned a row. Leave unrelated unique violations as conflicts. Never replace an existing row or mutate its guard or creation timestamp.

For patch, delete and merge, reconstruct results by the logical key and input ordinal. Reject duplicate or unexpected returned keys. SQLite inserts correlate each result with the individual statement. PostgreSQL keeps its set-based insert and the existing returned-row sequence. Do not promise input correlation for a multi-row PostgreSQL insert with database-generated keys.

Run SQLite statements in input order with immediate constraints. A child referencing a parent later in the same batch can fail. The caller must put that parent first. Do not reorder writes, defer foreign keys or re-read rows after triggers. A driver or decoding failure aborts immediately, even when earlier items had missed. Measure the 1,000-row case before considering a Rust batch optimization.

## Runtime and integration

### Driver and transactions

Use the workspace SQLx version with the `sqlite` feature enabled in [Cargo.toml](../../Cargo.toml). Add a direct `uuid` dependency with `v7` to [sqlx_ffi](../../ffi/sqlx_ffi/Cargo.toml). Update the lockfile before testing the frozen Lake build. Use PostgreSQL 18 for built-in [UUIDv7 generation](https://www.postgresql.org/docs/18/functions-uuid.html) and [time functions](https://www.postgresql.org/docs/18/functions-datetime.html). Require SQLite 3.38+ with JSON functions. Run version and capability checks when opening each pool, even when additional connections are created lazily.

Make `SQLx.withPool (target := …)` explicit. Check the URL scheme against the target and expose `Db.target` read-only. Split [sqlx_ffi](../../ffi/sqlx_ffi/src/lib.rs) into shared transport, PostgreSQL and SQLite modules. Replace the PostgreSQL-only external pool payload with one Rust enum containing `PgPool` or `SqlitePool`. Read it through exactly that type at every FFI entry point. Keep the transaction channel and use a driver-specific actor owning the concrete SQLx transaction. Have the pool and transaction paths call the same driver bind and decode functions. Update [the Lean externs](../../AppFrame/FFI/SQLx.lean) and [Rust exports](../../ffi/appframe_ffi/src/lib.rs) together.

- **SQLite files.** Use four connections by default, enable [foreign keys and a five-second busy timeout](https://raw.githubusercontent.com/launchbadge/sqlx/v0.8.6/sqlx-sqlite/src/options/mod.rs) on every connection and verify enforcement. Create files only with an explicit `createIfMissing` option. Leave journal mode unchanged. For in-memory fixtures, use one held connection with no idle or lifetime eviction. Use isolated temporary files for pooled integration tests.
- **Transactions.** SQLite permits [one writer at a time](https://www.sqlite.org/lang_transaction.html). Begin all SQLite `withTxIf` and `withTx` transactions using [`Pool.begin_with`](https://raw.githubusercontent.com/launchbadge/sqlx/v0.8.6/sqlx-core/src/pool/mod.rs) and `BEGIN IMMEDIATE`, including transactional HTTP batches that may read permissions first. This also reserves a writer for explicit read-only uses of these helpers. Ordinary pool reads do not start a write transaction. Keep PostgreSQL’s regular begin. Let each backend emit savepoint control statements. Release on success, roll back to the savepoint and release on failure. Never reacquire a pool connection within a transactional operation.
- **Errors.** Return structured driver failures across the FFI for query, execute, begin, commit and rollback. Carry backend, category, native code and internal detail. Replace [SQLSTATE message parsing](../../AppFrame/SQLx/Core.lean). Map SQLite primary-key and unique violations to conflict and foreign-key violations to the existing FK error. Keep PostgreSQL’s classifications. Preserve the underlying error when cleanup fails and discard an unusable connection. Do not retry handlers or batches automatically.

### HTTP, SDK and service boundaries

Require `target` when building repository routes. Return `Except PlanError (Api.Route …)` from the repository route constructors and propagate it through permission wrappers. Inside the router's `IO` builder, unwrap once per route with `IO.ofExcept` after formatting the error. Validate the entire reachable graph using the same traversal as [`buildQueryRouteSpec`](../../AppFrame/Repository/Queryable/Api.lean). Generate the SDK from that validated router. A route bound to a different target from the request handle fails before repository execution.

Add typed API errors and metadata for internal failure (500) and database busy (503). Map a generator failure to a generic 500 response, and busy or locked to 503. Remove the `.sqlError → .conflict` catch-all in all four write adapters. Keep malformed queries and oversized user filter lists at 400, invalid request fields at 422, inaccessible or missing rows at 404 and actual constraint or optimistic conflicts at 409. A failure while beginning or committing an outer batch must never yield a successful committed response.

Rename [`UserService.postgresSchema`](../../AppFrame/UserService.lean) to `UserService.tables`. Replace [the membership lookup](../../AppFrame/UserService/Permissions/Membership.lean) with an internal `Membership` query filtered by user and tenant IDs. Use the handle from the active state. Deduplicate tenants, split into groups of at most `min(200, bindBudget - 2)` for the user and limit parameters, and set the limit to that group's size. Combine all grants before checking permissions. A missing grant denies access. Never recurse through an authorized HTTP route or cache grants across batch entries. Check the case of 201 tenants so pagination cannot silently drop a grant.

Keep the [invoicing aggregate](../../ExampleBackend/InvoicingService/Models/CustomerInvoiceSummary.lean) in the removable example with a named PostgreSQL variant. Update its planning calls and schema script inputs. The example stays PostgreSQL-only for this release. Neither core tests nor SQLite startup may import it.

## Implementation sequence and acceptance tests

Complete these changes in order. Keep the PostgreSQL suite passing at each step. Migrate call sites, examples and current documentation together with each API change. Do not add compatibility aliases for removed PostgreSQL-specific core names.

1. **Extract contracts and isolate PostgreSQL.** Move the classes, metadata, attributes, derive handlers and planners. Include the data-only default descriptors and the PostgreSQL implementation of semantic defaults in this step. Update quoted Lean names, `public import` and `meta import` dependencies. Migrate string defaults in primitives and [insert fixtures](../../AppFrameTests/Repository/Insertable.lean) and name the target of every raw subquery. Build a model importing only `AppFrame`. Check its import graph excludes the drivers and concrete builders. Compare all existing PostgreSQL SQL and bind snapshots, including masked arrays, diagnostics and nested projection plans.
2. **Implement generator execution on PostgreSQL.** Add the typed resolver, transaction clock, slot binder and error path. Run the default tests below with a deterministic test action. Include a PostgreSQL mixed batch where only the middle row supplies a value and an unversioned merge where the candidate is discarded.
3. **Prove SQLite end to end.** Add the driver, error transport, target selection, DDL and scalar codecs. Introduce the dual-backend test runner below, marking unported database tests as PostgreSQL-only until they have shared fixtures. Create a core fixture with a supplied key, guard, nullable text and version. Insert, query and patch it through `SQLx.Db` on both engines. In a nested transaction, make the second patch stale on a different key. Assert the first update rolled back and the outer transaction remains usable.
4. **Complete reads and writes.** Cover storage boundaries, generated keys, query filtering, typed and graph projections, patch, delete and finally merge. Run each behavioral case against both backends. Force a small bind budget to test chunk boundaries. Test two parents sharing one component of a composite key and verify per-parent limits. Check shuffled results, both merge actions, mixed stale and missing keys, cross-guard collisions, optional guards and unrelated uniqueness failures.
5. **Verify services and concurrency.** Test permission changes inside transactions, the membership lookup across chunks, route capabilities, SDK schemas, error statuses and rollback after a generator failure. Hold a writer on one file connection, force the second to time out and assert one busy error with no replay. Release the first writer and verify the pool recovers. Run the removable example separately.

### Default tests that must pass

| Case | Expected observation |
| --- | --- |
| Pure planning, formatting, SDK generation, wrong target, denied request, duplicate supplied key, empty patch | Generator counter stays at zero. |
| Two omitted cells, one supplied value, one explicit nullable null | Exactly two calls in input and field order. The supplied value and SQL null survive. |
| Reuse one plan twice, then reuse after a rollback | Fresh per-cell values each time. Repeated references to one slot within an execution agree. |
| Several statements and a nested savepoint | All `now` fields use one transaction instant. A new outer transaction samples the clock again. Inject the SQLite clock to test this deterministically. On PostgreSQL compare with the database transaction timestamp. |
| Action throws or produces an invalid value on row two | No write statement runs, rollback occurs, and the HTTP body contains neither the value nor exception text. |
| Wrong action type, duplicate branch, missing target, guard override, application default on a `SET DEFAULT` FK | Compile-time or target validation error naming the offending model and field, before execution. |
| Wrapped ID inherited from another module and a foreign key of the same type | Omitted ID gets a UUIDv7. The foreign key has no inherited default. |
| The three-row `Receipt` example | Same request schema, different DDL. Two actions on PostgreSQL, five on SQLite. Direct SQL omission on the required SQLite field fails. Both repository inserts return typed values. |

### Test runner and completion

Extend [the harness](../../AppFrameTests/Harness.lean) with `@[test db]` for shared cases and `@[test db postgres]` or `@[test db sqlite]` for driver-specific ones. Add `--backend postgres|sqlite|both`, defaulting to `both` for database runs. [Main.lean](../../AppFrameTests/Main.lean) must select suites before starting any pool or `PgtestServer`. Unit and list modes open no connections. Run unit suites once and include the backend in database test names. Replace PostgreSQL-only [fixture setup](../../AppFrameTests/Repository/Insertable/SQLx.lean) in shared suites with emitted DDL and isolated tables.

Run these commands after implementation. The SQLite-only command must work without a running PostgreSQL server.

```sh
cargo build --frozen --release -p appframe_ffi
lake build
lake test -- --unit
lake test -- --db --backend sqlite
lake test -- --db --backend postgres
lake test
lake exe invoicing-service-tests
```

Update [the documentation index](../README.md), [schema deriving](../postgres.md), [SQLx](../state-and-sqlx.md), [querying](../querying.md), the CRUD guides and [testing](../testing.md) with the resulting public API and supported features. Include a runnable SQLite-only example that creates a schema, inserts a generated key and demonstrates a rolled-back batch without importing either service.
