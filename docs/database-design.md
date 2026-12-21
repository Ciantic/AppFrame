# Why each dialect builds its own SQL

Suppose a client creates two tasks together. The first has a client-assigned ID. The second needs a generated one. The caller expects two keys in input order and wants both tasks saved together. How many SQL statements should that take?

On PostgreSQL, AppFrame can send both rows in one statement. On SQLite, it issues a statement for each row. **The repository defines what counts as success. The dialect decides how to achieve it.** A transaction makes the two strategies equivalent to the caller if the second row fails.

## Why pass the whole batch to the dialect?

Consider the same request on the wire.

```json
[
  { "id": "01950000-0000-7000-8000-000000000011", "title": "Draft" },
  { "title": "Review" }
]
```

The [shared planner](../AppFrame/Planning.lean) checks batch limits and duplicate supplied keys, then encodes both rows. It preserves the missing ID as an omitted cell. That distinction matters for nullable fields too. An omitted value can request a default, while an explicit SQL null can clear a value.

The two compilers now have enough information to make different decisions.

- [PostgreSQL](../AppFrame/Postgres/Insert.lean) packs values into arrays by column. For the mixed ID column it sends a presence mask alongside the values. A `SELECT` over `unnest` can choose the supplied ID or `uuidv7()` for each row. The number of parameters grows with the active columns, even as the batch gets longer.
- [SQLite](../AppFrame/Sqlite/Insert.lean) builds each row's column list separately. It requests a generated UUID for the second row and binds it when the transaction runs. For a database-supplied default it can omit the column entirely. The bind budget applies to each statement separately.

If the repository called a renderer once per row, PostgreSQL would lose the opportunity to pack the batch. If it required one statement per batch, SQLite would lose the freedom to vary the column list. The [dialect contract](../AppFrame/Dialect.lean) therefore accepts the entire operation and returns a program of steps.

The same principle applies to patch, delete and merge. For example, [PostgreSQL merge](../AppFrame/Postgres/Merge.lean) can return the action from the database. [SQLite merge](../AppFrame/Sqlite/Merge.lean) can try an update, fall back to an insert when appropriate, and tag the returned row with the action. Both produce the same `MergeOutcome` for Lean callers.

## Where does query building belong?

Models describe allowed filters, field types and relations. The repository can check that a requested include exists, identify the join keys and assemble the resulting projection. The dialect owns the entire SQL statement, including predicates, parentheses, quoting, ordering, placeholders and pagination. Even a small fragment shared today can constrain a future dialect's syntax or parameter order.

An include illustrates why this boundary matters. Before the root query runs, the planner knows the relation but cannot know how many distinct parent keys will come back. The dialect supplies a [child template](../AppFrame/Repository/Plan.lean) that accepts those keys later. [PostgreSQL](../AppFrame/Postgres/Select.lean) can pack keys into arrays. [SQLite](../AppFrame/Sqlite/Select.lean) splits them into groups that fit the remaining bind budget after static filters. The repository can use both strategies with the same [projection loader](../AppFrame/Repository/Queryable/QueryPlan.lean).

## Why choose a dialect at the application boundary?

A model can derive `DbTable` and `DbQueryable` before an application chooses a database. The same query can be inspected twice without opening either pool.

```lean
-- With AppFrame.Postgres and AppFrame.Sqlite imported
let pg ← IO.ofExcept (TaskItem.query.planModels (target := .postgres))
let sq ← IO.ofExcept (TaskItem.query.planModels (target := .sqlite))
IO.println pg.sql
IO.println sq.sql
```

A model typeclass describes a property of the model. The choice of database belongs to the application, which may have several pools. Passing a `Sql.Dialect` record explicitly keeps that choice out of model types, relation graphs and handler signatures. An external package can supply another record without registering it in a central list.

There is a trade-off. Model attributes can name a dialect that has yet to be imported, so elaboration cannot catch every misspelled backend name. Selecting a dialect makes it possible to check support. Query routes validate their reachable sources at registration. Write routes validate the table. A missing subquery variant can therefore surface at startup, before a client calls the route.

Compiled plans retain a smaller [target](../AppFrame/Sql/Target.lean) containing the backend name and bind budget. The executor rejects a different backend or a handle with a smaller budget. A name is a compatibility promise from the dialect author. Two incompatible dialects sharing a name would defeat that check.

## Why separate planning, execution and the driver?

Printing a plan should never consume a UUID, run a user generator or open a transaction. The dialect records slots for generated values. [AppFrame.Db](../AppFrame/Db.lean) fills the slots inside the write transaction, runs the steps, checks for missed rows and decodes the results before committing. Reusing the plan generates fresh values. Nested writes share the outer transaction timestamp and use savepoints.

The driver supplies the connection and transaction operations. This lets a driver keep every step on one connection while [transactional batching](transactional-batching.md) gives handlers the same `AppFrame.Db` type for pools and transactions. A replacement driver inherits the repository's rollback and decoding behavior.

This design still makes assumptions. The shared write executor expects a result row for each successful item. A database that only reports an affected count needs a way to retrieve those rows. Dialects also share a vocabulary of logical types and operators. They can reject unsupported operations, but extending that vocabulary requires a framework change.

## How to check the boundary

The [default tests](../AppFrameTests/Defaults.lean) check the two insert strategies on the same batch. The [SQLite example](../ExampleSqliteMinimal/Main.lean) shows a stale version rolling back an earlier update. The [downstream package](../TestExternalDialect/Main.lean) goes further by supplying a third compiler and mock driver with SQLx disabled. It checks that neither built-in dialect is in scope and runs repository operations through a nested transaction.

For implementation steps and the runnable package, see [Adding a database dialect](dialects.md).
