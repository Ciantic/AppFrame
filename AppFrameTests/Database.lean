module

import AppFrame.Batching
import AppFrame.State
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer
import AppFrame.HTTP
import AppFrame.Postgres
import AppFrame.Sqlite
public import AppFrame.Db
public import AppFrameTests.Harness

namespace AppFrameTests.Database

open AppFrame AppFrame.Batching AppFrameTests.Harness

private inductive Orders
private inductive Audit
public inductive Reports
private inductive Cache

private instance : ServiceSchema Orders := { tables := [{ name := "orders" }] }
private instance : ServiceSchema Audit := { tables := [{
  name := "audit"
  foreignKeys := [{ columns := ["order_id"], refTable := "orders", refColumns := ["id"] }]
}] }
private instance : ServiceSchema Reports := { tables := [{ name := "reports" }] }
private instance : ServiceSchema Cache := { tables := [] }

private abbrev Business := Database `business .postgres [Orders, Audit]
private abbrev OrderDb := DbFor Orders .postgres

private structure AppState where
  reporting : Database `reporting .postgres [Reports]
  business : Business
  cache : Database `cache .sqlite [Cache]
  deriving State.Stateful, DatabaseState

/-- error: duplicate service AppFrameTests.Database.Reports on first and second -/
#guard_msgs in
private structure DuplicateSchema where
  first : Database `first .postgres [Reports]
  second : Database `second .postgres [Reports]
  deriving State.Stateful, DatabaseState

/-- error: duplicate database slot on first and second -/
#guard_msgs in
private structure DuplicateSlot where
  first : Database `same .postgres [Orders]
  second : Database `same .postgres [Reports]
  deriving State.Stateful, DatabaseState

private example : True := by
  fail_if_success have := inferInstanceAs (State.FromState AppState (DbFor Orders .sqlite))
  fail_if_success have := inferInstanceAs (State.FromState AppState (DbFor Unit .postgres))
  trivial

@[api_route]
private def writeOrder (db : OrderDb) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (1)"
  return "written"

@[api_route]
private def auditOrder (db : DbFor Audit .postgres) : IO String := do
  let rows ← db.query "SELECT id FROM placement_test WHERE id = 1"
  return toString rows.size

@[api_route]
private def failAudit (_db : DbFor Audit .postgres) : IO String :=
  throw <| IO.userError "rollback"

@[api_route]
private def writeReport (db : DbFor Reports .postgres) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (2)"
  return "reported"

@[api_route]
private def writeCache (db : DbFor Cache .sqlite) : IO String := do
  discard <| db.execute "INSERT INTO placement_test VALUES (3)"
  return "cached"

@[api_route]
private def crossDatabase (_orders : OrderDb) (_reports : DbFor Reports .postgres) : String :=
  "standalone"

private def tx (ops : Array BatchEntry) := BatchEntry.transaction none false ops
private def call (op : String) := BatchEntry.request none op

@[test db postgres "Service placement selects the right pool and validates the whole batch before writing."]
public def testPlacement (reporting : Db) : IO Unit := do
  let url ← FFI.PgtestServer.start
  SQLx.withPool url fun business => do
    SQLx.withPool "sqlite::memory:" (target := .sqlite) fun cache => do
      assertTrue "backend mismatch" (Database.ofDb (slot := `business) (backend := .postgres)
        (schemas := [Orders, Audit]) cache).toOption.isNone
      assertTrue "missing FK target" (Database.ofDb (slot := `split) (backend := .postgres)
        (schemas := [Audit]) business).toOption.isNone
      assertTrue "duplicate table" (Database.ofDb (slot := `duplicate) (backend := .postgres)
        (schemas := [Orders, Orders]) business).toOption.isNone
      let state : AppState := {
        reporting := ← IO.ofExcept (Database.ofDb reporting)
        business := ← IO.ofExcept (Database.ofDb business)
        cache := ← IO.ofExcept (Database.ofDb cache) }
      let ctx : State.WithCtx String AppState := ⟨"request", state⟩
      let source : RouteDatabase (State.WithCtx String AppState) := .service Orders
      assertTrue "missing route table" (source.checkTable { name := "reports" }).toOption.isNone
      assertEq "composed schema" ((← IO.ofExcept (Database.tables Business)).map (·.name)) ["orders", "audit"]
      for db in [reporting, business, cache] do
        discard <| db.execute "CREATE TABLE placement_test (id INT PRIMARY KEY)"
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
      for (db, id) in [(business, 1), (reporting, 2), (cache, 3)] do
        assertEq "independent commits" (← db.query s!"SELECT id FROM placement_test WHERE id = {id}").size 1
        discard <| db.execute "DROP TABLE placement_test"

end AppFrameTests.Database
