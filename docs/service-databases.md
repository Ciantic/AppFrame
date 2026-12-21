# Choosing a database for a service

A PostgreSQL query in `sendInvoices` needs the pool that contains invoices. Two pools can speak the same SQL dialect and hold completely different data. The service names its required schema and dialect. The application chooses which pool holds that schema.

## Declare what the operation needs

A service declares its tables and subqueries together. Each entry takes a Lean model, so renaming a model or dropping its table instance produces a compile error. Here is a shortened version of the [invoicing declaration](../ExampleBackend/InvoicingService/Database.lean).

```lean
namespace InvoicingService

public opaque schema : ServiceSchema .postgres := .of [
  .table Customer,
  .table Invoice,
  .subquery CustomerInvoiceSummary
]

public abbrev InvoiceDb := DbFor schema

end InvoicingService
```

Lean uses the backend in `ServiceSchema .postgres` to select the table and subquery instances and to infer the backend of `DbFor schema`. It rejects a SQLite object in this schema or a PostgreSQL schema on a SQLite field. If invoicing also needs a SQLite cache, give the cache its own named schema and state field.

A reusable service can take the backend as a parameter. For example, [UserService.schema](../AppFrame/UserService.lean) returns `ServiceSchema b`. The application chooses one backend for the whole declaration with `UserService.schema .postgres`.

The same value identifies the service in handler signatures and supplies its database objects at runtime. Use `opaque` to give the declaration a distinct identity even if another service has exactly the same objects. The service schema groups application models independently of SQL namespaces.

A helper can now use PostgreSQL syntax and parameter binding directly.

```lean
private def lookupInvoice (db : InvoiceDb) (id : InvoiceId) :=
  db.query "SELECT id FROM invoices WHERE id = $1" #[id]
```

The handle also provides `execute`, `queryRaw` and `executeRaw`. Use `db.db` for operations on the underlying [Db](../AppFrame/Db.lean), such as typed repository queries. The wrapper selects a session. SQL permissions still depend on the database user.

See the [invoicing declaration](../ExampleBackend/InvoicingService/Database.lean) and [sendInvoices](../ExampleBackend/InvoicingService/Operations/sendInvoices.lean). The handler still returns placeholder IDs. If it later sends external messages, mark it `@[not_transactional]` or write an outbox record inside the transaction.

## Place services in application state

Import `AppFrame.State`, `AppFrame.Database.Deriving` and the concrete dialect modules in the application. Import `AppFrame.Batching` before declaring attributed handlers for transaction inference. It also imports the database deriving handler.

```lean
public abbrev BusinessDb := Database `business .postgres
  [UserService.schema .postgres, InvoicingService.schema]

public structure AppState where
  reporting : Database `reporting .postgres [Reports.schema]
  business : BusinessDb
  cache : Database `cache .sqlite [Cache.schema]
  deriving State.Stateful, DatabaseState
```

Here `Reports` and `Cache` stand for other services. The [example backend](../ExampleBackend/Router.lean) only needs the business field. It keeps invoicing with users because [Invoice.tenantRel](../ExampleBackend/InvoicingService/Models/Invoice.lean) references the tenant table. Adding a third service to that list leaves `InvoiceDb` unchanged.

`State.Stateful` generates field getters and setters. `DatabaseState` proves that each named schema belongs to its field and derives the corresponding binding. It rejects duplicate slot names and repeated placement of the same schema. A handler requesting a missing service or the wrong backend fails to compile when mounted.

Wrap pools at startup, inside their lifetime.

```lean
SQLx.withPool url (target := Database.dialect BusinessDb) fun pool => do
  let business : BusinessDb ← IO.ofExcept (Database.ofDb pool)
  -- Construct the server state using business here.
```

`Database.ofDb` validates the declared composition. `Database.tables BusinessDb` validates the same table list for offline DDL. It rejects duplicate tables, missing foreign key targets and unsatisfied declared subquery dependencies. List referenced tables first. These checks cannot identify a swapped connection string or detect drift in a live database.

## Route queries and writes

Pass the service selection to any repository route builder. The binding supplies the planning dialect and looks up the current session on every request.

```lean
let r ← r.addRouteE (queryRoute Invoice "/api/invoices"
  (database := .service InvoicingService.schema))
```

Registration checks tables and subqueries reachable through includes. A `.subquery` entry gets both the SQL and its table dependencies from the model's `Queryable` instance. To enable table dependency checks, declare `reads := [Invoice]` alongside the SQL as in [CustomerInvoiceSummary](../ExampleBackend/InvoicingService/Models/CustomerInvoiceSummary.lean). AppFrame checks that the database includes the declared tables. It does not parse the SQL to check whether the list is complete. `Database.schema BusinessDb` returns the complete validated definition. Only the table entries contribute to DDL.

For a single runtime-selected `Db`, use `(database := .single db.target)` and, for batching, declare `instance : DatabaseState AppState := .single _`. This explicit adapter uses the state's unique `Db` and skips service composition checks.

## Share a transaction

A transaction block can mix operations from several services on the same field. The executor replaces that field with the active transaction. Every binding reads the updated state, including through `State.WithCtx`. Separate top-level blocks can use different fields. A block spanning two fields fails validation before any entries run, even if both use PostgreSQL.

Include database-backed authorization in that decision. The [example router](../ExampleBackend/Router.lean) uses `ScopedPermissionChecker.memberships` to resolve the current user-service session. Custom middleware and authorizers should add their service schema names to `RouteMeta.databaseKeys` and read the session from request state. Capturing a pool bypasses transaction replacement.

Run `lake test -- --db --backend postgres Database` for the [multi-pool test](../AppFrameTests/Database.lean) or `lake exe invoicing-service-tests --db` for the [example route and permission checks](../ExampleBackend/InvoicingServiceTests/Mockdata.lean).
