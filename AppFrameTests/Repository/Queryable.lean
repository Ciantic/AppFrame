module

import AppFrame
import AppFrame.Postgres
import AppFrame.Planning
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Queryable

open AppFrame
open AppFrame.Repository.Queryable
open AppFrameTests.Harness

private structure OrgId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure OrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure OrderLineId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_order (name),
  db_query_ops {
    id : (eq, any),
    name : (eq, iLike)
  }]
private structure Org where
  id : OrgId
  name : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (total, number, createdAt),
  db_query_ops {
    id, orgId : (eq, any),
    number : (eq, neq, startsWith, endsWith, contains, like, iLike, isNull),
    total : (eq, gt, gte, lt, lte, between),
    tags : (contains, overlaps, containsAll),
    deletedAt : (isNull)
  }]
private structure TestOrder where
  id : OrderId
  orgId : Option OrgId := none
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  createdAt : Primitives.CreatedAt
  deletedAt : Primitives.DeletedAt := {}
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (amount),
  db_query_ops {
    id, orderId : (eq, any),
    amount : (eq, gte, lte)
  }]
private structure TestOrderLine where
  id : OrderLineId
  orderId : OrderId
  label : String
  amount : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_relation]
private def orgRel : Relations.Relation TestOrder Org :=
  { name := "org", cardinality := .optionalOne, includable := true,
    joinColumns := [("orgId", "id")] }

@[db_relation]
private def linesRel : Relations.Relation TestOrder TestOrderLine :=
  { name := "lines", cardinality := .many, includable := true,
    joinColumns := [("id", "orderId")] }

deriving instance HasQueryGraph for TestOrder

private def buildTestGraph : Except String QueryGraph := do
  let g : QueryGraph := QueryGraph.empty
  let g ← g.addRelation (b := .postgres) orgRel
  g.addRelation (b := .postgres) linesRel

@[test "Typed builder and wire round trip."]
public def testTypedBuilderAndWireRoundTrip : IO Unit := do
  let graph ← match buildTestGraph with
    | .ok g => pure g
    | .error e => throw <| IO.userError s!"graph failed: {e}"
  let c := TestOrder.cols
  let childQuery :=
    TestOrderLine.query
      |>.select [TestOrderLine.Field.id, TestOrderLine.Field.label, TestOrderLine.Field.amount]
      |>.filter (TestOrderLine.cols.amount.gte 100)
      |>.orderBy [TestOrderLine.cols.amount.desc]
      |>.limit 10
      |>.offset 0
  let q :=
    TestOrder.query
      |>.select [TestOrder.Field.id, TestOrder.Field.number, TestOrder.Field.total]
      |>.filters [
        c.number.startsWith "ORD-",
        c.deletedAt.isNull,
        Filter.or [
          c.total.between 100 500,
          Filter.and [c.tags.contains "vip", c.number.iLike "%2026%"]
        ]
      ]
      |>.includeRef orgRel (select := some [Org.Field.id, Org.Field.name])
      |>.includeMany linesRel childQuery
      |>.orderBy [c.total.desc, c.number.asc]
      |>.limit 20
      |>.offset 40
  let json := q.toJson
  let parsed : Query TestOrder ← match Query.fromJson? .postgres json graph with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"fromJson? failed: {e}\njson: {json.pretty}"
  assertTrue "wire round-trip JSON is idempotent" (parsed.toJson == json)
  assertTrue "round-trip preserves select" (parsed.raw.select == q.raw.select)
  assertTrue "round-trip preserves orderBy" (parsed.raw.orderBy == q.raw.orderBy)
  assertTrue "round-trip preserves limit" (parsed.raw.limit == q.raw.limit)
  assertTrue "round-trip preserves offset" (parsed.raw.offset == q.raw.offset)
  assertTrue "round-trip preserves filter count" (parsed.raw.filters.length == q.raw.filters.length)
  assertTrue "round-trip preserves include count" (parsed.raw.includes.length == q.raw.includes.length)

@[test "Key collision fallback round trip."]
public def testKeyCollisionFallbackRoundTrip : IO Unit := do
  let c := TestOrder.cols
  let q :=
    TestOrder.query
      |>.filters [
        Filter.or [c.total.gt 10, c.total.lt 5],
        Filter.or [c.number.eq "A", c.number.eq "B"]
      ]
  let json := q.toJson
  let jsonStr := json.compress
  assertTrue "collision falls back to explicit and" (jsonStr.contains "\"and\"")
  let parsed : Query TestOrder ← match Query.fromJson? .postgres json (graph := HasQueryGraph.graph (b := .postgres) TestOrder) with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"collision round-trip failed: {e}"
  assertTrue "collision round-trip JSON is idempotent" (parsed.toJson == json)
  match parsed.raw.filters with
  | [.and [_, _]] => pure ()
  | other => throw <| IO.userError s!"expected single top-level `and` with 2 `or` children, got {repr other}"

@[test "JSON validation errors."]
public def testJsonValidationErrors : IO Unit := do
  let graph ← match buildTestGraph with
    | .ok g => pure g
    | .error e => throw <| IO.userError e
  let expectErr (label : String) (s : String) (limits : QueryLimits := {}) : IO Unit := do
    match Lean.Json.parse s with
    | .error e => throw <| IO.userError s!"bad test json {label}: {e}"
    | .ok j =>
      match (Query.fromJson? .postgres j graph limits : Except String (Query TestOrder)) with
      | .ok q => throw <| IO.userError s!"FAIL [{label}]: expected error, got {repr q}"
      | .error _ => pure ()

  expectErr "unknown top-level key" "{\"filter\": {}}"
  expectErr "empty select" "{\"select\": []}"
  expectErr "unknown select field" "{\"select\": [\"nope\"]}"
  expectErr "non-orderable field" "{\"orderBy\": [\"tags asc\"]}"
  expectErr "invalid order direction" "{\"orderBy\": [\"total sideways\"]}"
  expectErr "disallowed op on field" "{\"filters\": {\"total__iLike\": \"1%\"}}"
  expectErr "unknown field in filter" "{\"filters\": {\"nope\": 1}}"
  expectErr "empty any array" "{\"filters\": {\"id__any\": []}}"
  expectErr "limit zero" "{\"limit\": 0}"
  expectErr "limit over max" "{\"limit\": 201}"
  expectErr "filter on ref include" "{\"include\": {\"org\": {\"filters\": {\"name\": \"Acme\"}}}}"
  expectErr "include depth exceeded"
    "{\"include\": {\"lines\": {\"select\": [\"id\"]}}}"
    { maxIncludeDepth := 0 }
  expectErr "filter depth exceeded"
    "{\"filters\": {\"or\": [{\"and\": [{\"total\": 1}]}]}}"
    { maxFilterDepth := 1 }
  expectErr "filter nodes exceeded"
    "{\"filters\": {\"total__gt\": 1, \"total__lt\": 10}}"
    { maxFilterNodes := 1 }

@[test "Wire param decoder."]
public def testWireParamDecoder : IO Unit := do
  let jEmpty ← match decodeQueryWireParam "" with
    | .ok j => pure j
    | .error e => throw <| IO.userError e
  assertTrue "empty q decodes to {}" (jEmpty == Lean.Json.mkObj [])

  let jRaw ← match decodeQueryWireParam "{\"limit\":5}" with
    | .ok j => pure j
    | .error e => throw <| IO.userError e
  assertTrue "raw json q" ((jRaw.getObjValAs? Nat "limit").toOption == some 5)

  -- {"limit":10} in base64url: eyJsaW1pdCI6MTB9
  let jB64Url ← match decodeQueryWireParam "eyJsaW1pdCI6MTB9" with
    | .ok j => pure j
    | .error e => throw <| IO.userError e
  assertTrue "base64url q" ((jB64Url.getObjValAs? Nat "limit").toOption == some 10)

@[test "SQL rendering."]
public def testSqlRendering : IO Unit := do
  let c := TestOrder.cols
  let id1 : OrderId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let q :=
    TestOrder.query
      |>.select [TestOrder.Field.id, TestOrder.Field.total]
      |>.filters [
        c.id.any [id1],
        c.deletedAt.isNull,
        c.number.startsWith "100%_\\",
        c.tags.overlaps ["a", "b"],
        c.tags.contains "vip",
        Filter.or [c.total.between 10 20, c.total.gte 100]
      ]
      |>.orderBy [c.total.desc]
      |>.limit 25
      |>.offset 5
  let rendered ← match AppFrame.Planning.renderSelect q .postgres with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"renderSql failed: {e}"
  let expectedSql :=
    "SELECT \"id\", \"total\" FROM \"test_orders\" WHERE \"id\" = ANY($1) AND \"deletedAt\" IS NULL AND \"number\" LIKE $2 ESCAPE '\\' AND \"tags\" && $3 AND $4 = ANY(\"tags\") AND (\"total\" BETWEEN $5 AND $6 OR \"total\" >= $7) ORDER BY \"total\" DESC, \"id\" ASC LIMIT $8 OFFSET $9"
  assertTrue s!"rendered SQL mismatch:\nactual:   {rendered.sql}\nexpected: {expectedSql}"
    (rendered.sql == expectedSql)
  assertTrue "param count is 9" (rendered.binds.size == 9)
  assertTrue "startsWith escaped" ((rendered.binds[1]?.bind (·.asConst?)) == some (.text "100\\%\\_\\\\%"))
  assertTrue "limit bound as int64" ((rendered.binds[7]?.bind (·.asConst?)) == some (.int64 25))
  assertTrue "offset bound as int64" ((rendered.binds[8]?.bind (·.asConst?)) == some (.int64 5))

  -- Child batch select with per-parent paging uses ROW_NUMBER()
  let childRaw :=
    (TestOrderLine.query
      |>.select [TestOrderLine.Field.id, TestOrderLine.Field.amount]
      |>.orderBy [TestOrderLine.cols.amount.desc]
      |>.limit 3
      |>.offset 1).raw
  let tpl ← match AppFrame.Postgres.Select.childPlanner .postgres
      ["lines"]
      (Queryable.source .postgres TestOrderLine)
      (Queryable.columns .postgres TestOrderLine)
      [("id", "orderId")]
      childRaw
      true [] {} with
    | .ok t => pure t
    | .error e => throw <| IO.userError s!"childPlanner failed: {e}"
  let stmts ← match tpl.instantiate #[#[.uuid "01950000-0000-7000-8000-000000000001"]] with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"instantiate failed: {e}"
  let some batchRendered := stmts[0]? | throw <| IO.userError "expected 1 child batch statement"
  assertTrue "child batch includes ROW_NUMBER" (batchRendered.sql.contains "ROW_NUMBER() OVER (PARTITION BY \"orderId\"")
  assertTrue "child batch selects orderId internally" (batchRendered.sql.contains "\"orderId\"")

@[test "Projection JSON omits absent."]
public def testProjectionJsonOmitsAbsent : IO Unit := do
  let p : TestOrder.Projection :=
    { id := .present ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
      number := .present none
      total := .absent }
  let j := Lean.toJson p
  assertTrue "id is present" (j.getObjVal? "id" |>.toOption |>.isSome)
  assertTrue "number is explicit null" ((j.getObjVal? "number").toOption == some Lean.Json.null)
  assertTrue "total is omitted" (j.getObjVal? "total" |>.toOption |>.isNone)

@[projection_of TestOrder]
private structure TestOrderBrief where
  id : OrderId
  number : Option String
  total : Int64
  deriving BEq, Repr

@[test "`@[projection_of]` metadata and relation lookup."]
public def testProjectionOfMetadata : IO Unit := do
  assertTrue "selectCols match DTO fields"
    (@QueryProjection.selectCols .postgres TestOrder TestOrderBrief inferInstance inferInstance == ["id", "number", "total"])
  assertTrue "extraJoinCols empty for scalar DTO"
    (@QueryProjection.extraJoinCols .postgres TestOrder TestOrderBrief inferInstance inferInstance == [])
  assertTrue "relationNames empty for scalar DTO"
    (@QueryProjection.relationNames .postgres TestOrder TestOrderBrief inferInstance inferInstance == [])

@[test "From JSON with includes."]
public def testFromJsonWithIncludes : IO Unit := do
  let c := TestOrder.cols
  let rc := TestOrderLine.cols
  let orgId : OrgId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let q :=
    TestOrder.query
      |>.select [TestOrder.Field.id, TestOrder.Field.number, TestOrder.Field.total]
      |>.filters [
        c.orgId.eq orgId,
        c.deletedAt.isNull,
        Filter.or [
          c.total.between 100 500,
          c.number.iLike "%VIP%"
        ]
      ]
      |>.includeMany linesRel (
        TestOrderLine.query
          |>.select [TestOrderLine.Field.id, TestOrderLine.Field.label, TestOrderLine.Field.amount]
          |>.filter (rc.amount.gte 0)
          |>.orderBy [rc.amount.desc]
          |>.limit 5
      )
      |>.orderBy [c.total.desc]
      |>.limit 20
  let json := Lean.toJson q
  let parsed : Query TestOrder ← match Query.fromJson? .postgres json (graph := HasQueryGraph.graph (b := .postgres) TestOrder) with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"Lean.fromJson? failed: {e}\njson: {json.pretty}"
  assertTrue "round-trip JSON is idempotent" (parsed.toJson == json)

@[db_order (orderCount, totalSum, tiebreaker := [orgId]),
  db_query_ops {
    orgId : (eq, any),
    orderCount : (eq, gte),
    totalSum : (eq, gt, gte, lt, lte)
  },
  db_subquery (reads := [TestOrder], AppFrame.Sql.Backend.postgres := r#"
    SELECT o."orgId", COUNT(*) AS "orderCount", COALESCE(SUM(o."total"), 0)::BIGINT AS "totalSum"
    FROM "test_orders" o
    GROUP BY o."orgId";
  "#)]
private structure OrgOrderTotals where
  orgId : OrgId
  orderCount : Int64 := 0
  totalSum : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

@[db_order (tiebreaker := [orgId]),
  db_query_ops { orgId : (eq) },
  db_subquery (AppFrame.Sql.Backend.postgres := "SELECT o.\"orgId\", SUM(o.\"total\")::BIGINT AS \"totalSum\" FROM \"test_orders\" o GROUP BY o.\"orgId\"")]
private structure OrgOrderTotalsTiebreakerOnly where
  orgId : OrgId
  totalSum : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

@[db_order (totalSum, tiebreaker := []),
  db_query_ops { orgId : (eq) },
  db_subquery (reads := [TestOrder], AppFrame.Sql.Backend.postgres := "SELECT o.\"orgId\", SUM(o.\"total\")::BIGINT AS \"totalSum\" FROM \"test_orders\" o GROUP BY o.\"orgId\"")]
private structure OrgOrderTotalsNoTb where
  orgId : OrgId
  totalSum : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

@[db_relation]
private def orgOrderTotalsOrgRel : Relations.Relation OrgOrderTotals Org :=
  { name := "org", cardinality := .one, includable := true,
    joinColumns := [("orgId", "id")] }

@[db_relation]
private def orgTotalsRel : Relations.Relation Org OrgOrderTotals :=
  { name := "totals", cardinality := .many, includable := true,
    joinColumns := [("id", "orgId")] }

@[test "Subquery Queryable SQL, primary key tie-breaker, relations, and wire round-trip."]
public def testSubqueryQueryable : IO Unit := do
  let .subquery _ _ omitted _ := Queryable.source .postgres OrgOrderTotalsTiebreakerOnly
    | throw <| IO.userError "expected subquery without declared dependencies"
  assertEq "omitted reads defaults to an empty list" omitted []
  match Queryable.source .postgres OrgOrderTotals with
  | .subquery name sql reads tb =>
    assertEq "subquery dependencies" reads [Sql.Table.schema (b := .postgres) TestOrder]
    assertTrue "source name is OrgOrderTotals" (name == "OrgOrderTotals")
    assertTrue "postgres SQL present" (sql.forBackend .postgres |>.isSome)
    assertTrue "tiebreaker from @[db_order]" (tb == ["orgId"])
  | .table _ _ => throw <| IO.userError "expected QuerySource.subquery"

  let c := OrgOrderTotals.cols
  let q :=
    OrgOrderTotals.query
      |>.filter (c.totalSum.gte 100)
      |>.orderBy [c.totalSum.desc]
      |>.limit 10
  let rendered ← match AppFrame.Planning.renderSelect q .postgres with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"renderSql failed: {e}"
  assertTrue "FROM wraps subquery as __appframe_src"
    (rendered.sql.contains "FROM (SELECT o.\"orgId\", COUNT(*) AS \"orderCount\", COALESCE(SUM(o.\"total\"), 0)::BIGINT AS \"totalSum\"")
  assertTrue "FROM alias is __appframe_src"
    (rendered.sql.contains ") AS \"__appframe_src\" WHERE \"totalSum\" >= $1 ORDER BY \"totalSum\" DESC, \"orgId\" ASC LIMIT $2")

  -- Model with tiebreaker := [] has no tie-breaker ORDER BY
  let renderedNoTb ← match AppFrame.Planning.renderSelect (OrgOrderTotalsNoTb.query |>.limit 5) .postgres with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"renderSql no-tb failed: {e}"
  assertTrue "tiebreaker := [] subquery has no ORDER BY" (!renderedNoTb.sql.contains "ORDER BY")

  -- Model with tiebreaker-only @[db_order (tiebreaker := [orgId])] appends ORDER BY "orgId" ASC
  let renderedTbOnly ← match AppFrame.Planning.renderSelect (OrgOrderTotalsTiebreakerOnly.query |>.limit 5) .postgres with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"renderSql tb-only failed: {e}"
  assertTrue "tiebreaker-only subquery appends ORDER BY orgId ASC"
    (renderedTbOnly.sql.contains "ORDER BY \"orgId\" ASC LIMIT $1")

  -- Relations both from and to a subquery model, including paged .many with ROW_NUMBER()
  let graph ← match (do
    let g : QueryGraph := QueryGraph.empty
    let g ← g.addRelation (b := .postgres) orgOrderTotalsOrgRel
    g.addRelation (b := .postgres) orgTotalsRel) with
    | .ok g => pure g
    | .error e => throw <| IO.userError s!"subquery graph failed: {e}"

  let plan ← match (Org.query
      |>.includeMany orgTotalsRel (
        OrgOrderTotals.query
          |>.orderBy [c.totalSum.desc]
          |>.limit 2
      )) |>.planProjections .postgres (graph := graph) with
    | .ok p => pure p
    | .error e => throw <| IO.userError s!"planProjections failed: {e}"
  assertTrue "table->subquery paged include uses __appframe_src inside __appframe_sub"
    ((toString plan).contains "AS \"__appframe_src\"" && (toString plan).contains "AS \"__appframe_sub\"")

  -- Wire JSON round-trip
  let wireJson := Lean.toJson q
  let decoded : Query OrgOrderTotals ← match Query.fromJson? .postgres wireJson graph with
    | .ok dq => pure dq
    | .error e => throw <| IO.userError s!"Query.fromJson? failed: {e}"
  assertTrue "subquery Query wire round-trip" (decoded.toJson == wireJson)

end AppFrameTests.Repository.Queryable
