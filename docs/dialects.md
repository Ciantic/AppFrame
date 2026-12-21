# Adding a database dialect

A batch of two inserts can be one PostgreSQL statement with two rows packed into column arrays, or two SQLite statements with different sets of columns. A model should describe the same two inserts in either case. AppFrame hands the entire batch to a dialect so it can choose the strategy.

There are two extension points. [Sql.Dialect](../AppFrame/Dialect.lean) compiles logical operations to statements without opening a connection. [Driver](../AppFrame/Db.lean) supplies the database operations that execute them. Both are ordinary Lean records, so an application can use several implementations at once and pass them explicitly.

For the reasoning behind these boundaries, see [Why each dialect builds its own SQL](database-design.md).

## Try a separate package

[The downstream test](../TestExternalDialect/Main.lean) implements a tiny command language and an in-memory test driver. Run it from the project root.

```sh
lake -d TestExternalDialect exe external-dialect
```

Its [lakefile](../TestExternalDialect/lakefile.lean) opts out of the bundled SQLx adapter. A package that supplies its own driver can do the same, adjusting the dependency path.

```lean
require AppFrame from ".." with NameMap.empty.insert `sqlx "false"
```

This leaves HTTP and regex support enabled. The built-in SQLx adapter supports PostgreSQL and SQLite. An external driver can bring its own native library and manage pool lifetime around the call to `Db.ofDriver dialect driver`.

## Give the dialect an identity

Choose a unique, stable backend name. The same case-sensitive string identifies plans, errors and model overrides. Models can compile before the dialect is imported.

```lean
@[db_default (label := byBackend (probe := app token))]
private structure Note where
  id : String
  label : String
  deriving DbTable, DbKeys, DbInsertable
```

Use `DefaultSpec.resolveFor` and `BackendSql.forBackend` with that identity. The attribute handlers reject duplicate names. A typo in a backend name can only be detected when a dialect requests the missing variant. Return a structured planning error for an absent default or subquery. A common `app` default works on every backend. The dialect decides whether semantic defaults like `now` can run in SQL.

A dialect carries a `Target` consisting of the backend identity and bind budget. Plans keep that small value. Execution rejects a different identity or a tighter budget before calling the driver. Implementations with incompatible SQL or storage conventions need distinct identities.

## Compile the operations

Import `AppFrame.Dialect` for the contracts. [PostgreSQL](../AppFrame/Postgres.lean) and [SQLite](../AppFrame/Sqlite.lean) show how to assemble the callbacks.

- **Schema and reads** — emit DDL, validate sources and render a root statement from a `RawQuery`. For includes, produce a `ChildTemplate` that can turn parent keys into one or more statements within the bind budget. The repository traverses the graph and assembles projections.
- **Writes** — each compiler receives column metadata, requested return columns and all encoded rows. An omitted cell is `none`. An explicit SQL null is `some .null`. The dialect owns quoting, parameter order, storage encoding, guards, version checks, batching and diagnostic queries. Compare [PostgreSQL insert](../AppFrame/Postgres/Insert.lean) with [SQLite insert](../AppFrame/Sqlite/Insert.lean).
- **Generated values** — allocate slots in input and field order. Bind slots directly or use `Bind.computed` to pack them. The executor fills slots inside the transaction, so planning stays pure and executing the same plan twice generates fresh values.
- **Results** — supply aliases and logical types in `Statement.resultColumns`. The executor calls `decodeStorage` before model decoding. Return insert rows in input order. For keyed writes the repository reconstructs order by key. Merge rows need an `_mergeAction` value of `INSERT` or `UPDATE`, which can also come from a step tag.

The shared write executor expects a result row per successful item. It supports a conditional fallback on an empty result. A driver that only reports affected counts needs a strategy to supply the required rows. Logical types and filter operators use the shared vocabulary. Reject unsupported features during validation or planning.

## Connect a driver

Provide a session for ordinary queries and a `beginTx` callback that returns a transaction pinned to one connection. Its query, execute, commit, rollback and savepoint callbacks must operate on that connection. Map native errors to `DriverError` and supply a UUID generator if the dialect requests application-generated UUIDv7 values.

Import `AppFrame.Repository.Insertable.Db` for insert methods or `AppFrame.Repository.Api` for the standard routes. Put the resulting `AppFrame.Db` in application state. [Transactional batching](transactional-batching.md) swaps in a transactional handle through `SetState`, so handlers keep using the same API.
