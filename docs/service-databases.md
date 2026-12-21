# Choosing a database for a service

A PostgreSQL query in `sendInvoices` needs the pool that contains invoices. Two pools can speak the same SQL dialect and hold completely different data. The service names its required schema and dialect. The application chooses which pool holds that schema.

## Declare what the operation needs

A service schema is a group of tables. It can span SQL namespaces, and several services can contribute tables to the same namespace. Give the group a unique Lean type in a module that imports models and can be imported by operations.

```lean
namespace InvoicingService

public inductive Schema

public instance : AppFrame.ServiceSchema Schema where
  tables := InvoicingService.tables

public abbrev InvoiceDb := AppFrame.DbFor Schema .postgres

end InvoicingService
```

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
  [UserService.Schema, InvoicingService.Schema]

public structure AppState where
  reporting : Database `reporting .postgres [Reports.Schema]
  business : BusinessDb
  cache : Database `cache .sqlite [Cache.Schema]
  deriving State.Stateful, DatabaseState
```

Here `Reports` and `Cache` stand for other services. The [example backend](../ExampleBackend/Router.lean) only needs the business field. It keeps invoicing with users because [Invoice.tenantRel](../ExampleBackend/InvoicingService/Models/Invoice.lean) references the tenant table. Adding a third service to that list leaves `InvoiceDb` unchanged.

`State.Stateful` generates field getters and setters. `DatabaseState` proves membership of each marker in its field's list and derives the corresponding binding. It rejects duplicate slot names and duplicate placement of a marker. A handler requesting a missing service or the wrong backend fails to compile when mounted. Use concrete state structures and named marker types. Each marker has one placement per application state.

Wrap pools at startup, inside their lifetime.

```lean
SQLx.withPool url (target := Database.dialect BusinessDb) fun pool => do
  let business : BusinessDb ← IO.ofExcept (Database.ofDb pool)
  -- Construct the server state using business here.
```

`Database.ofDb` checks the backend and the declared composition. `Database.tables BusinessDb` validates the same table list for offline DDL. It rejects duplicate tables, missing foreign key targets and unsatisfied declared subquery dependencies. List referenced tables first. These checks cannot identify a swapped connection string or detect drift in a live database.

## Route queries and writes

Pass the service selection to any repository route builder. The binding supplies the planning dialect and looks up the current session on every request.

```lean
let r ← r.addRouteE (queryRoute Invoice "/api/invoices"
  (database := .service InvoicingService.Schema))
```

Registration checks tables reachable through includes. For `@[db_subquery]`, list the source name and the tables read by its SQL in `ServiceSchema.subqueries`. The [invoice summary](../ExampleBackend/InvoicingService/Database.lean) shows how to obtain the source name from `Queryable.source`. AppFrame does not parse the SQL to infer additional dependencies.

For a single runtime-selected `Db`, use `(database := .single db.target)` and, for batching, declare `instance : DatabaseState AppState := .single _`. This explicit adapter uses the state's unique `Db` and skips service composition checks.

## Share a transaction

A transaction block can mix operations from several services on the same field. The executor replaces that field with the active transaction. Every binding reads the updated state, including through `State.WithCtx`. Separate top-level blocks can use different fields. A block spanning two fields fails validation before any entries run, even if both use PostgreSQL.

Include database-backed authorization in that decision. The [example router](../ExampleBackend/Router.lean) uses `ScopedPermissionChecker.memberships` to resolve the current user-service session. Custom middleware and authorizers should add their service marker names to `RouteMeta.databaseKeys` and read the session from request state. Capturing a pool bypasses transaction replacement.

Run `lake test -- --db --backend postgres Database` for the [multi-pool test](../AppFrameTests/Database.lean) or `lake exe invoicing-service-tests --db` for the [example route and permission checks](../ExampleBackend/InvoicingServiceTests/Mockdata.lean).
