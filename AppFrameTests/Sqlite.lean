module

import Lean.Data.Json
import AppFrame
import AppFrame.Planning
import AppFrame.Sqlite
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
import AppFrame.SQLx
import AppFrame.Repository.Queryable.Db
import AppFrame.Repository.Queryable.Api
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Insertable.Api
import AppFrame.Repository.Patchable.Db
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Sqlite

open AppFrame
open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.SQLx
open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure SqItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

private structure SqJsonObj where
  k : String
  deriving DbColumn, BEq, Repr

private structure SqRichModel where
  id : SqItemId
  big : Int64
  flag : Bool
  ratio : Float
  price : Primitives.Decimal 18 4
  created : Std.Time.Timestamp
  d : Std.Time.PlainDate
  payload : SqJsonObj
  optPayload : Option SqJsonObj := none
  tags : List String := []
  deriving DbTable, DbKeys, DbInsertable, DbQueryable, BEq, Repr

private structure SqWideDecimal where
  id : SqItemId
  amount : Primitives.Decimal 19 2
  deriving DbTable, DbKeys, DbInsertable

@[db_query_ops {
  id : (eq, any),
  label : (eq, like)
}]
private structure SqLikeModel where
  id : SqItemId
  label : String
  deriving DbTable, DbKeys, DbQueryable

@[db_primary_key (k1, k2)]
private structure SqCompParent where
  k1 : String
  k2 : String
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbQueryable, BEq, Repr

@[db_order (seq),
  db_query_ops {
    id, p1, p2 : (eq, any),
    seq : (eq, gte)
  }]
private structure SqCompChild where
  id : SqItemId
  p1 : String
  p2 : String
  seq : Int64
  deriving DbTable, DbKeys, DbInsertable, DbQueryable, BEq, Repr

@[db_relation]
private def sqCompChildrenRel : Relations.Relation SqCompParent SqCompChild :=
  { name := "children"
    cardinality := .many
    includable := true
    joinColumns := [("k1", "p1"), ("k2", "p2")] }

deriving instance HasQueryGraph for SqCompParent

private structure SqVersioned where
  id : SqItemId
  label : String
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

private structure SqRouteState where
  db : AppFrame.Db
  deriving State.FromState

@[test "SQLite DDL and planner reject unsupported types, namespaces, RLS, and operators."]
public def testSqliteCapabilityRejections : IO Unit := do
  -- Decimal precision > 18 rejected
  match Planning.emitSchemaStatements .sqlite [Sql.Table.schema SqWideDecimal] with
  | .error (.unsupportedType .sqlite "sq_wide_decimals" "amount" _) => pure ()
  | other => throw <| IO.userError s!"expected unsupportedType for Decimal 19 2, got {repr other}"

  -- Schema namespace rejected
  let nsSchema : TableSchema := { Sql.Table.schema SqVersioned with schemaName := some "custom" }
  match Planning.emitSchemaStatements .sqlite [nsSchema] with
  | .error (.unsupportedFeature .sqlite _ detail) =>
    assertTrue "schema namespace error mentions custom" (detail.contains "custom")
  | other => throw <| IO.userError s!"expected unsupportedFeature for schemaName, got {repr other}"

  -- RLS rejected
  let rlsSchema : TableSchema := { Sql.Table.schema SqVersioned with rlsEnabled := true }
  match Planning.emitSchemaStatements .sqlite [rlsSchema] with
  | .error (.unsupportedFeature .sqlite _ _) => pure ()
  | other => throw <| IO.userError s!"expected unsupportedFeature for RLS, got {repr other}"

  -- `like` operator rejected at route registration on SQLite
  match Queryable.Api.publicQueryRoute (S := SqRouteState) SqLikeModel "/api/sq-like" (database := .single .sqlite) with
  | .error (.unsupportedOperator .sqlite "sq_like_models" "label" "like") => pure ()
  | .error e => throw <| IO.userError s!"expected unsupportedOperator like, got {e}"
  | .ok _ => throw <| IO.userError "expected SQLite route registration to reject `like` operator"

@[test db sqlite "SQLite storage boundaries: ints, Decimal(18,4), pre-epoch timestamps, dates/times, JSON null vs SQL NULL, arrays, CHECK constraints."]
public def testSqliteStorageBoundaries (db : Db) : IO Unit := do
  let lowLevelSchema : TableSchema := {
    name := "sq_low_level"
    primaryKey := ["id"]
    columns := [
      { name := "id", sqlType := .uuid, primaryKey := true },
      { name := "small", sqlType := .int16 },
      { name := "med", sqlType := .int32 },
      { name := "t", sqlType := .plainTime },
      { name := "dt", sqlType := .plainDateTime },
      { name := "raw", sqlType := .bytea },
      { name := "j", sqlType := .jsonb },
      { name := "optJ", sqlType := .jsonb, nullable := true }
    ]
  }
  resetTables db [Sql.Table.schema SqRichModel, lowLevelSchema]

  -- Pre-epoch timestamp (-0.5s before 1970-01-01T00:00:00Z = 1969-12-31T23:59:59.500000Z)
  let preEpoch := Std.Time.Timestamp.ofNanosecondsSinceUnixEpoch (-500000000)
  let d := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 30
  let t := Std.Time.PlainTime.ofHourMinuteSecondsNano 7 8 9 123456000
  let dt : Std.Time.PlainDateTime := { date := d, time := t }
  let raw := ByteArray.mk #[0x00, 0xde, 0xad, 0xbe, 0xef]

  let row1 ← match ← db.insertOneReturning (M := SqRichModel) {
      big := -9000000000000000000
      flag := true
      ratio := 3.25
      price := ⟨"-12345678901234.5678"⟩
      created := preEpoch
      d
      payload := { k := "v1" }
      optPayload := none
      tags := ["alpha", "beta"]
    } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"insert row1 failed: {e}"

  assertEq "big" row1.big (-9000000000000000000)
  assertEq "flag" row1.flag true
  assertEq "price" row1.price.value "-12345678901234.5678"
  assertEq "pre-epoch timestamp" row1.created preEpoch
  assertEq "PlainDate" row1.d d
  assertEq "payload" row1.payload { k := "v1" }
  assertEq "SQL NULL optPayload" row1.optPayload none
  assertEq "tags array" row1.tags ["alpha", "beta"]

  -- Insert row with zero decimal + empty tags
  let row2 ← match ← db.insertOneReturning (M := SqRichModel) {
      big := 0
      flag := false
      ratio := 0.0
      price := ⟨"0.0000"⟩
      created := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
      d
      payload := { k := "v2" }
      optPayload := some { k := "opt" }
      tags := []
    } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"insert row2 failed: {e}"
  assertEq "optPayload some" row2.optPayload (some { k := "opt" })
  assertEq "zero decimal canonical" row2.price.value "0.0000"
  assertEq "empty tags" row2.tags []

  -- Low-level storage boundaries: Int16, Int32, PlainTime, PlainDateTime, ByteArray, JSON "null" vs SQL NULL
  let id1 := "01950000-0000-7000-8000-000000000555"
  let id2 := "01950000-0000-7000-8000-000000000556"
  discard <| db.execute
    "INSERT INTO \"sq_low_level\" (\"id\", \"small\", \"med\", \"t\", \"dt\", \"raw\", \"j\", \"optJ\") VALUES ($1, $2, $3, $4, $5, $6, $7, $8)"
    #[.text id1, .int16 (-32768), .int32 2147483647, toSqlValue t, toSqlValue dt, toSqlValue raw, .text "null", .null]
  discard <| db.execute
    "INSERT INTO \"sq_low_level\" (\"id\", \"small\", \"med\", \"t\", \"dt\", \"raw\", \"j\", \"optJ\") VALUES ($1, $2, $3, $4, $5, $6, $7, $8)"
    #[.text id2, .int16 32767, .int32 (-2147483648), toSqlValue t, toSqlValue dt, toSqlValue ByteArray.empty, .text "{\"ok\":true}", .text "null"]

  let llRows ← db.queryTyped
    "SELECT \"small\", \"med\", \"t\", \"dt\", \"raw\", \"j\", \"optJ\" FROM \"sq_low_level\" ORDER BY \"id\""
    #[]
    #[{ alias := "small", sqlType := .int16 },
      { alias := "med", sqlType := .int32 },
      { alias := "t", sqlType := .plainTime },
      { alias := "dt", sqlType := .plainDateTime },
      { alias := "raw", sqlType := .bytea },
      { alias := "j", sqlType := .jsonb },
      { alias := "optJ", sqlType := .jsonb, nullable := true }]
  assertEq "llRows count" llRows.size 2
  expectCol "Int16 min" llRows[0]! "small" (-32768 : Int16)
  expectCol "Int32 max" llRows[0]! "med" (2147483647 : Int32)
  expectCol "PlainTime roundtrip" llRows[0]! "t" t
  expectCol "PlainDateTime roundtrip" llRows[0]! "dt" dt
  expectCol "ByteArray roundtrip" llRows[0]! "raw" raw
  expectCol "JSON null in non-nullable j" llRows[0]! "j" Lean.Json.null
  expectCol "SQL NULL in nullable optJ" llRows[0]! "optJ" (none : Option Lean.Json)
  expectCol "JSON null in nullable optJ distinct from SQL NULL" llRows[1]! "optJ" (some Lean.Json.null)

  -- CHECK constraint rejects out-of-range int16
  assertThrows "CHECK rejects int16 overflow" do
    discard <| db.execute "UPDATE \"sq_low_level\" SET \"small\" = 40000"
  -- CHECK constraint rejects out-of-range int32
  assertThrows "CHECK rejects int32 overflow" do
    discard <| db.execute "UPDATE \"sq_low_level\" SET \"med\" = 3000000000"
  -- CHECK constraint rejects non-0/1 boolean
  assertThrows "CHECK rejects invalid boolean" do
    discard <| db.execute "UPDATE \"sq_rich_models\" SET \"flag\" = 2"
  -- CHECK constraint rejects invalid JSON in jsonb column
  assertThrows "CHECK rejects invalid json" do
    discard <| db.execute "UPDATE \"sq_low_level\" SET \"j\" = '{bad'"
  -- CHECK constraint rejects non-array JSON in tags
  assertThrows "CHECK rejects non-array json in tags" do
    discard <| db.execute "UPDATE \"sq_rich_models\" SET \"tags\" = '{\"a\":1}'"

@[test db sqlite "Composite-key includes chunk cleanly under small bindBudget with shared key components and per-parent limits."]
public def testCompositeIncludeChunking (db : Db) : IO Unit := do
  resetTables db [Sql.Table.schema SqCompParent, Sql.Table.schema SqCompChild]
  discard <| db.insert (M := SqCompParent) #[
    { k1 := "A", k2 := "1", name := "A1" },
    { k1 := "A", k2 := "2", name := "A2" },
    { k1 := "B", k2 := "1", name := "B1" },
    { k1 := "B", k2 := "2", name := "B2" },
    { k1 := "C", k2 := "1", name := "C1" }
  ]
  discard <| db.insert (M := SqCompChild) #[
    { p1 := "A", p2 := "1", seq := 10 },
    { p1 := "A", p2 := "1", seq := 20 },
    { p1 := "A", p2 := "2", seq := 30 },
    { p1 := "B", p2 := "1", seq := 40 },
    { p1 := "B", p2 := "2", seq := 50 },
    { p1 := "C", p2 := "1", seq := 60 }
  ]

  -- Plan with tiny bindBudget := 6 so 5 composite parents (10 binds) MUST split into multiple chunks!
  let tinyTarget : Dialect := { Dialect.sqlite with bindBudget := 6 }
  let q := SqCompParent.query
    |>.includeMany sqCompChildrenRel (
      SqCompChild.query
        |>.select [SqCompChild.Field.seq]
        |>.orderBy [SqCompChild.cols.seq.desc]
        |>.limit 1
    )
  let plan ← IO.ofExcept <| (q.planProjections tinyTarget (graph := HasQueryGraph.graph SqCompParent)).mapError (IO.userError ∘ toString)
  -- Verify chunking produces multiple statements when instantiated with 5 composite keys
  let some inc := plan.includes[0]? | throw <| IO.userError "missing children include"
  let keyTuples : Array (Array SqlValue) := #[
    #[.text "A", .text "1"], #[.text "A", .text "2"], #[.text "B", .text "1"],
    #[.text "B", .text "2"], #[.text "C", .text "1"]
  ]
  let chunkedStmts ← IO.ofExcept <| (inc.instantiate keyTuples).mapError (IO.userError ∘ toString)
  assertTrue s!"expected multiple chunks under bindBudget=6, got {chunkedStmts.size}" (chunkedStmts.size >= 3)

  -- Execute against live SQLite DB and verify every parent got its exact top child
  let projs ← db.executePlan plan
  assertEq "all 5 parents returned" projs.size 5
  let findTopSeq (name : String) : IO (Option Int64) := do
    for p in projs do
      let j := Lean.toJson p
      if (j.getObjValAs? String "name").toOption == some name then
        match j.getObjVal? "children" with
        | .ok (.arr #[c0]) => return (c0.getObjValAs? Int64 "seq").toOption
        | _ => return none
    return none
  assertEq "A1 top seq" (← findTopSeq "A1") (some 20)
  assertEq "A2 top seq" (← findTopSeq "A2") (some 30)
  assertEq "B1 top seq" (← findTopSeq "B1") (some 40)
  assertEq "B2 top seq" (← findTopSeq "B2") (some 50)
  assertEq "C1 top seq" (← findTopSeq "C1") (some 60)

@[test db "UserService membershipPermissionChecker chunks cleanly across 205 tenants and sees in-tx changes."]
public def testMembershipCheckerChunkingAndTx (db : Db) : IO Unit := do
  resetTables db [
    Sql.Table.schema UserService.Tenant,
    Sql.Table.schema UserService.User,
    Sql.Table.schema UserService.Membership
  ]
  let uid : UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  discard <| db.insert (M := UserService.User) #[{ id := .present uid, userName := "chunk-user" }]

  let pRead := UserService.Permission.of "doc" "read"
  let mut tenants : Array UserService.Tenant.Insert := #[]
  let mut memberships : Array UserService.Membership.Insert := #[]
  let mut checks : Array UserService.Permissions.ScopedPermission := #[]
  for i in [:205] do
    let hex := Nat.toDigits 16 (0x1000 + i) |> String.ofList
    let tid : UserService.TenantId := ⟨⟨s!"01950000-0000-7000-8000-00000000{hex}"⟩⟩
    tenants := tenants.push { id := .present tid, name := s!"T-{i}" }
    memberships := memberships.push { userId := uid, tenantId := tid, permissions := [pRead] }
    checks := checks.push (.tenant tid pRead)

  discard <| db.insert (M := UserService.Tenant) tenants (limits := { maxBatchSize := 300 })
  discard <| db.insert (M := UserService.Membership) memberships (limits := { maxBatchSize := 300 })

  let principal : UserService.Permissions.Principal := { subject := .user uid (some "chunk-user") }
  let checker := UserService.Permissions.membershipPermissionChecker db
  assertTrue "205-tenant check succeeds across chunk boundary" (← checker.checkAll principal checks)

  -- Add one ungranted 206th tenant -> denied
  let missingTid : UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-00000000ffff"⟩⟩
  assertTrue "206th missing tenant denied" (!(← checker.checkAll principal (checks.push (.tenant missingTid pRead))))

  -- Inside a transaction, granting membership for missingTid is visible to a tx-bound checker!
  db.withTx fun tx => do
    discard <| tx.insert (M := UserService.Tenant) #[{ id := .present missingTid, name := "T-tx" }]
    discard <| tx.insert (M := UserService.Membership) #[{ userId := uid, tenantId := missingTid, permissions := [pRead] }]
    let txChecker := UserService.Permissions.membershipPermissionChecker tx
    assertTrue "in-tx grant visible to tx checker" (← txChecker.checkAll principal #[.tenant missingTid pRead])

@[test db sqlite "Nested transaction rollback on stale version leaves outer SQLite transaction usable."]
public def testNestedTxStaleVersionRecovery (db : Db) : IO Unit := do
  resetTables db [Sql.Table.schema SqVersioned]
  let item ← match ← db.insertOneReturning (M := SqVersioned) { label := "v0" } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed failed: {e}"

  db.withTx fun tx => do
    let v1 ← match ← tx.patchOne (M := SqVersioned) { id := item.id, version := item.version, label := .present "v1" } with
      | .ok r => pure r
      | .error e => throw <| IO.userError s!"patch v1 failed: {e}"
    -- Stale version inside nested tx fails and rolls back savepoint cleanly
    match ← tx.patchOne (M := SqVersioned) { id := item.id, version := { value := 0 }, label := .present "stale" } with
    | .error (.versionConflict _) => pure ()
    | other => throw <| IO.userError s!"expected versionConflict, got {other.isOk}"
    -- Outer tx is still usable and can patch with v1.version
    let v2 ← match ← tx.patchOne (M := SqVersioned) { id := item.id, version := v1.version, label := .present "v2" } with
      | .ok r => pure r
      | .error e => throw <| IO.userError s!"patch v2 failed: {e}"
    assertEq "outer tx committed version 2" v2.version.value 2

@[test db sqlite "Route target mismatch is rejected before execution."]
public def testRouteTargetMismatch (db : Db) : IO Unit := do
  resetTables db [Sql.Table.schema SqVersioned]
  -- Build a Postgres-targeted insert route, then invoke it against a SQLite Db!
  let pgRoute : Api.Route SqRouteState _ ← match Insertable.Api.publicInsertRoute SqVersioned "/api/pg-only" (database := .single .postgres) with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"route build failed: {e}"
  let ep := pgRoute.toHttpEndpoint?.get!
  let res ← ep.handler ({ db } : SqRouteState) {
    method := "POST"
    path := "/api/pg-only"
    body := "[{\"label\":\"oops\"}]"
  }
  assertEq "target mismatch returns 500" res.status 500
  let rows ← db.query "SELECT count(*) AS cnt FROM \"sq_versioneds\""
  expectCol "zero rows written on target mismatch" rows[0]! "cnt" (0 : Int64)

@[test db sqlite "SQLite file pool contention returns .busy (HTTP 503) without retry, and recovers after writer releases."]
public def testSqliteBusy503AndRecovery (_db : Db) : IO Unit := do
  let tmpPath := ".lake/build/appframe_sqlite_busy_test.db"
  -- Clean up any stale files from previous runs
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (tmpPath ++ suffix) catch _ => pure ()
  try
    let url := s!"sqlite:{tmpPath}"
    SQLx.withPool url (target := .sqlite) (config := { maxConnections := some 1, busyTimeoutMs := 50, createIfMissing := true }) fun poolA => do
      resetTables poolA [Sql.Table.schema SqVersioned]
      SQLx.withPool url (target := .sqlite) (config := { maxConnections := some 1, busyTimeoutMs := 50 }) fun poolB => do
        let route : Api.Route SqRouteState _ ← match Insertable.Api.publicInsertRoute SqVersioned "/api/sq-v" (database := .single .sqlite) with
          | .ok r => pure r
          | .error e => throw <| IO.userError s!"route build failed: {e}"
        let ep := route.toHttpEndpoint?.get!

        -- Hold a write transaction open on poolA while poolB tries to write
        poolA.withTx fun txA => do
          discard <| txA.insertOne (M := SqVersioned) { label := "from-A" }
          -- Direct repository call on poolB must return .busy
          match ← poolB.insertOne (M := SqVersioned) { label := "from-B-busy" } with
          | .error (.busy _) => pure ()
          | .error e => throw <| IO.userError s!"expected .busy from poolB, got {e}"
          | .ok _ => throw <| IO.userError "expected .busy from poolB, got ok"
          -- HTTP route on poolB must return 503
          let res503 ← ep.handler ({ db := poolB } : SqRouteState) {
            method := "POST"
            path := "/api/sq-v"
            body := "[{\"label\":\"from-B-http\"}]"
          }
          assertEq "busy maps to HTTP 503" res503.status 503

        -- After poolA commits and releases lock, poolB recovers cleanly
        let okRow ← match ← poolB.insertOneReturning (M := SqVersioned) { label := "from-B-recovered" } with
          | .ok r => pure r
          | .error e => throw <| IO.userError s!"poolB recovery failed: {e}"
        assertEq "recovered label" okRow.label "from-B-recovered"
  finally
    for suffix in ["", "-wal", "-shm"] do
      try IO.FS.removeFile (tmpPath ++ suffix) catch _ => pure ()

end AppFrameTests.Sqlite
