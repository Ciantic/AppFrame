module

import AppFrame.Batching
import AppFrame.State
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer
import AppFrame.HTTP
public import AppFrame.Postgres
public import AppFrame.Sqlite
public import AppFrame.Database
public import AppFrameTests.Harness

namespace AppFrameTests.Database

open AppFrame AppFrame.Batching AppFrameTests.Harness

private opaque orders : ServiceSchema .postgres := .of [.tableSchema { name := "orders" }]
private opaque audit : ServiceSchema .postgres := .of [.tableSchema {
  name := "audit"
  foreignKeys := [{ columns := ["order_id"], refTable := "orders", refColumns := ["id"] }]
}]
public opaque reports : ServiceSchema .postgres := .of [.tableSchema { name := "reports" }]
private opaque cacheSchema (b : Sql.Backend) : ServiceSchema b := .of []
private opaque missing : ServiceSchema .sqlite := .of []

private abbrev Business := Database `business .postgres [orders, audit]
private abbrev OrderDb := DbFor orders

private structure AppState where
  reporting : Database `reporting .postgres [reports]
  business : Business
  cache : Database `cache .sqlite [cacheSchema .sqlite]
  deriving State.Stateful, DatabaseState

/-- error: duplicate service AppFrameTests.Database.reports on first and second -/
#guard_msgs in
private structure DuplicateSchema where
  first : Database `first .postgres [reports]
  second : Database `second .postgres [reports]
  deriving State.Stateful, DatabaseState

/-- error: duplicate database slot on first and second -/
#guard_msgs in
private structure DuplicateSlot where
  first : Database `same .postgres [orders]
  second : Database `same .postgres [reports]
  deriving State.Stateful, DatabaseState

private example : True := by
  let localTable : SchemaObject .sqlite := .tableSchema { name := "local" }
  fail_if_success have : ServiceSchema .postgres := .of [localTable]
  fail_if_success have := Database `mixed .postgres [orders, cacheSchema .sqlite]
  fail_if_success have : RouteDatabase AppState .sqlite := .service orders
  fail_if_success have := inferInstanceAs (State.FromState AppState (DbFor missing))
  trivial

@[api_route]
private def writeOrder (db : OrderDb) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (1)"
  return "written"

@[api_route]
private def auditOrder (db : DbFor audit) : IO String := do
  let rows ← db.query "SELECT id FROM placement_test WHERE id = 1"
  return toString rows.size

@[api_route]
private def failAudit (_db : DbFor audit) : IO String :=
  throw <| IO.userError "rollback"

@[api_route]
private def writeReport (db : DbFor reports) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (2)"
  return "reported"

@[api_route]
private def writeCache (db : DbFor (cacheSchema .sqlite)) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (3)"
  return "cached"

@[api_route]
private def crossDatabase (_orders : OrderDb) (_reports : DbFor reports) : String :=
  "standalone"

private def tx (ops : Array BatchEntry) := BatchEntry.transaction none false ops
private def call (op : String) := BatchEntry.request none op

@[test db postgres "Service placement selects the right pool and validates the whole batch before writing."]
public def testPlacement (reporting : Db .postgres) : IO Unit := do
  let url ← FFI.PgtestServer.start
  SQLx.withPool url (target := .postgres) fun business => do
    SQLx.withPool (b := .sqlite) "sqlite::memory:" (target := .sqlite) fun cache => do
      assertTrue "missing FK target" (Database.ofDb (slot := `split) (backend := .postgres)
        (schemas := [audit]) business).toOption.isNone
      assertTrue "duplicate table" (Database.ofDb (slot := `duplicate) (backend := .postgres)
        (schemas := [orders, orders]) business).toOption.isNone
      let state : AppState := {
        reporting := ← IO.ofExcept (Database.ofDb reporting)
        business := ← IO.ofExcept (Database.ofDb business)
        cache := ← IO.ofExcept (Database.ofDb cache) }
      let ctx : State.WithCtx String AppState := ⟨"request", state⟩
      let source : RouteDatabase (State.WithCtx String AppState) .postgres := .service orders
      assertTrue "missing route table" (source.checkTable { name := "reports" }).toOption.isNone
      assertEq "composed schema" ((← IO.ofExcept (Database.tables Business)).map (·.name)) ["orders", "audit"]
      discard <| reporting.execute "CREATE TABLE placement_test (id INT PRIMARY KEY)"
      discard <| business.execute "CREATE TABLE placement_test (id INT PRIMARY KEY)"
      discard <| cache.execute "CREATE TABLE placement_test (id INT PRIMARY KEY)"
      let router : Api.Router (State.WithCtx String AppState) := Api.Router.empty
        |>.addRoute writeOrder.route
        |>.addRoute auditOrder.route
        |>.addRoute failAudit.route
        |>.addRoute writeReport.route
        |>.addRoute writeCache.route
        |>.addRoute crossDatabase.route
      let exec ← IO.ofExcept (BatchExecutor.build router.routes)
      let run := exec.execute {} ctx
      let mixed ← run #[call "writeOrder", tx #[call "auditOrder", tx #[call "writeReport"]]]
      assertTrue "nested mixed transaction" mixed.toOption.isNone
      assertTrue "two dependencies" (exec.validate #[tx #[call "crossDatabase"]]).toOption.isNone
      assertEq "no earlier writes" (← business.query "SELECT * FROM placement_test").size 0
      let rolled ← IO.ofExcept (← run #[tx #[call "writeOrder", call "auditOrder", call "failAudit"]])
      let #[.transaction _ false #[.request _ 200 _, .request _ 200 (some (.str "1")), .request _ 500 _]] := rolled
        | throw <| IO.userError s!"shared read or rollback failed: {Lean.toJson rolled}"
      assertEq "shared rollback" (← business.query "SELECT * FROM placement_test").size 0
      discard <| IO.ofExcept (← run #[tx #[call "writeOrder"], tx #[call "writeReport"], tx #[call "writeCache"]])
      assertEq "independent commits" (← business.query "SELECT id FROM placement_test WHERE id = 1").size 1
      discard <| business.execute "DROP TABLE placement_test"
      assertEq "independent commits" (← reporting.query "SELECT id FROM placement_test WHERE id = 2").size 1
      discard <| reporting.execute "DROP TABLE placement_test"
      assertEq "independent commits" (← cache.query "SELECT id FROM placement_test WHERE id = 3").size 1
      discard <| cache.execute "DROP TABLE placement_test"

end AppFrameTests.Database
