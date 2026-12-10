module

import AppFrame
public import AppFrame.SQLx.Core
import AppFrame.Repository.Queryable.SQLx
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Queryable.SQLx

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.SQLx
open AppFrameTests.Harness

private structure QOrgId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QOrderLineId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_order (name),
  db_query_ops id (eq, any),
  db_query_ops name (eq, iLike)]
private structure QOrg where
  id : QOrgId
  name : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (total, number),
  db_query_ops id (eq, any),
  db_query_ops orgId (eq, any),
  db_query_ops number (eq, startsWith, iLike, isNull),
  db_query_ops total (eq, gt, gte, lt, lte, between),
  db_query_ops tags (contains, overlaps, containsAll),
  db_query_ops deletedAt (isNull)]
private structure QOrder where
  id : QOrderId
  orgId : Option QOrgId := none
  number : Option String := none
  total : Int64 := 0
  tags : List String := []
  deletedAt : Primitives.DeletedAt := {}
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (amount),
  db_query_ops id (eq, any),
  db_query_ops orderId (eq, any),
  db_query_ops amount (eq, gte, lte)]
private structure QOrderLine where
  id : QOrderLineId
  orderId : QOrderId
  label : String
  amount : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_relation]
private def qOrderOrgRel : Relations.Relation QOrder QOrg :=
  { name := "org", cardinality := .optionalOne, includable := true,
    joinColumns := [("orgId", "id")] }

@[db_relation]
private def qOrderLinesRel : Relations.Relation QOrder QOrderLine :=
  { name := "lines", cardinality := .many, includable := true,
    joinColumns := [("id", "orderId")] }

@[projection_of QOrg]
private structure QOrgSummary where
  id : QOrgId
  name : String
  deriving BEq, Repr

@[projection_of QOrderLine]
private structure QOrderLineSummary where
  id : QOrderLineId
  label : String
  amount : Int64
  deriving BEq, Repr

@[projection_of QOrder]
private structure QOrderBrief where
  id : QOrderId
  number : Option String
  total : Int64
  deriving BEq, Repr

@[projection_of QOrder]
private structure QOrderSummary where
  id : QOrderId
  number : Option String
  total : Int64
  org : Option QOrgSummary
  lines : Array QOrderLineSummary
  deriving BEq, Repr

private def setupTables (db : Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"q_order_lines\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"q_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"q_orgs\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"q_orgs\" (\"id\" uuid PRIMARY KEY, \"name\" text NOT NULL)"
  discard <| db.execute
    "CREATE TABLE \"q_orders\" (
      \"id\" uuid PRIMARY KEY,
      \"orgId\" uuid NULL REFERENCES \"q_orgs\"(\"id\"),
      \"number\" text NULL,
      \"total\" int8 NOT NULL,
      \"tags\" text[] NOT NULL DEFAULT '{}'::text[],
      \"deletedAt\" timestamptz NULL
    )"
  discard <| db.execute
    "CREATE TABLE \"q_order_lines\" (
      \"id\" uuid PRIMARY KEY,
      \"orderId\" uuid NOT NULL REFERENCES \"q_orders\"(\"id\"),
      \"label\" text NOT NULL,
      \"amount\" int8 NOT NULL
    )"

  let org1 := "01950000-0000-7000-8000-000000000011"
  let org2 := "01950000-0000-7000-8000-000000000012"
  discard <| db.execute "INSERT INTO \"q_orgs\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)"
    #[.uuid org1, .text "Acme", .uuid org2, .text "Beta"]

  let ord1 := "01950000-0000-7000-8000-000000000101"
  let ord2 := "01950000-0000-7000-8000-000000000102"
  let ord3 := "01950000-0000-7000-8000-000000000103"
  discard <| db.execute
    "INSERT INTO \"q_orders\" (\"id\", \"orgId\", \"number\", \"total\", \"tags\", \"deletedAt\") VALUES
      ($1, $2, 'ORD-100', 300, ARRAY['vip','eu'], NULL),
      ($3, $4, NULL, 150, ARRAY['retail'], NULL),
      ($5, NULL, 'ORD-999', 500, ARRAY['vip'], '2026-01-01T00:00:00Z')"
    #[.uuid ord1, .uuid org1, .uuid ord2, .uuid org2, .uuid ord3]

  discard <| db.execute
    "INSERT INTO \"q_order_lines\" (\"id\", \"orderId\", \"label\", \"amount\") VALUES
      ('01950000-0000-7000-8000-000000001001', $1, 'Line A', 100),
      ('01950000-0000-7000-8000-000000001002', $1, 'Line B', 200),
      ('01950000-0000-7000-8000-000000001003', $1, 'Line C', 50),
      ('01950000-0000-7000-8000-000000001004', $2, 'Line D', 150)"
    #[.uuid ord1, .uuid ord2]

@[test db "Query models and operators."]
public def testQueryModelsAndOperators (db : Db) : IO Unit := do
  setupTables db
  let c := QOrder.cols
  let rows ← db.queryModels (
    QOrder.query
      |>.filters [
        c.deletedAt.isNull,
        c.tags.contains "vip",
        c.total.between 200 400
      ]
      |>.orderBy [c.total.desc]
  )
  assertTrue "expected 1 matching order" (rows.size == 1)
  match rows[0]? with
  | some r => assertTrue "expected ORD-100" (r.number == some "ORD-100")
  | none => throw <| IO.userError "missing row 0"

  let overlapRows ← db.queryModels (
    QOrder.query
      |>.filters [c.deletedAt.isNull, c.tags.overlaps ["eu", "retail"]]
      |>.orderBy [c.total.asc]
  )
  assertTrue "expected 2 non-deleted orders" (overlapRows.size == 2)
  match overlapRows[0]?, overlapRows[1]? with
  | some r0, some r1 =>
    assertTrue "first is total 150" (r0.total == 150)
    assertTrue "second is total 300" (r1.total == 300)
  | _, _ => throw <| IO.userError "missing overlap rows"

@[test db "Split query includes and projections."]
public def testSplitQueryIncludesAndProjections (db : Db) : IO Unit := do
  setupTables db
  let graph ← match (do
    let g := QueryGraph.empty
    let g ← g.addRelation qOrderOrgRel
    g.addRelation qOrderLinesRel) with
    | .ok g => pure g
    | .error e => throw <| IO.userError e

  let c := QOrder.cols
  let lc := QOrderLine.cols
  -- Notice `orgId` and `id` are NOT in `select` on QOrder, yet split-query includes still work
  -- and unrequested `orgId`/`id` remain `.absent` in the returned Projection!
  let q :=
    QOrder.query
      |>.select [QOrder.Field.number, QOrder.Field.total]
      |>.filter c.deletedAt.isNull
      |>.includeRef qOrderOrgRel (select := some [QOrg.Field.name])
      |>.includeMany qOrderLinesRel (
        QOrderLine.query
          |>.select [QOrderLine.Field.label, QOrderLine.Field.amount]
          |>.filter (lc.amount.gte 100)
          |>.orderBy [lc.amount.desc]
          |>.limit 1
      )
      |>.orderBy [c.total.desc]

  let projs ← db.queryProjections q graph
  assertTrue "expected 2 projections" (projs.size == 2)

  -- First order: total 300, number "ORD-100", org "Acme", top line "Line B" (200)
  let some p0 := projs[0]?
    | throw <| IO.userError "missing projection 0"
  assertTrue "p0.id is absent" p0.id.isAbsent
  assertTrue "p0.orgId is absent" p0.orgId.isAbsent
  assertTrue "p0.number is ORD-100" (p0.number == .present (some "ORD-100"))
  let j0 := Lean.toJson p0
  assertTrue "j0 omits id" (j0.getObjVal? "id" |>.toOption |>.isNone)
  assertTrue "j0.org.name == Acme" ((j0.getObjVal? "org" >>= (·.getObjValAs? String "name")).toOption == some "Acme")
  let lines0 ← match j0.getObjVal? "lines" with
    | .ok (.arr xs) => pure xs
    | _ => throw <| IO.userError s!"expected lines array in {j0.compress}"
  assertTrue "p0 has 1 line due to per-parent limit 1" (lines0.size == 1)
  assertTrue "p0 top line is Line B" ((lines0[0]!.getObjValAs? String "label").toOption == some "Line B")

  -- Second order: total 150, number null, org "Beta", top line "Line D" (150)
  let some p1 := projs[1]?
    | throw <| IO.userError "missing projection 1"
  assertTrue "p1.number is explicit null" (p1.number == .present none)
  let j1 := Lean.toJson p1
  assertTrue "j1.number is JSON null" ((j1.getObjVal? "number").toOption == some Lean.Json.null)
  assertTrue "j1.org.name == Beta" ((j1.getObjVal? "org" >>= (·.getObjValAs? String "name")).toOption == some "Beta")
  let lines1 ← match j1.getObjVal? "lines" with
    | .ok (.arr xs) => pure xs
    | _ => throw <| IO.userError s!"expected lines array in {j1.compress}"
  assertTrue "p1 has 1 line" (lines1.size == 1)
  assertTrue "p1 line is Line D" ((lines1[0]!.getObjValAs? String "label").toOption == some "Line D")

@[test db "Query into scalar DTO."]
public def testQueryIntoScalarDto (db : Db) : IO Unit := do
  setupTables db
  let c := QOrder.cols
  let briefs ← db.queryInto QOrderBrief (
    QOrder.query
      |>.filter c.deletedAt.isNull
      |>.orderBy [c.total.desc]
  )
  let [b0, b1] := briefs.toList
    | throw <| IO.userError s!"expected 2 briefs, got {briefs.size}"
  assertTrue "brief 0 number" (b0.number == some "ORD-100")
  assertTrue "brief 0 total" (b0.total == 300)
  assertTrue "brief 1 number is none" b1.number.isNone
  assertTrue "brief 1 total" (b1.total == 150)

private def expectThrows {α : Type} (label : String) (act : IO α) : IO Unit := do
  let threw ← try
    discard <| act
    pure false
  catch _ =>
    pure true
  assertTrue s!"expected error for {label}" threw

@[test db "Query into nested DTO."]
public def testQueryIntoNestedDto (db : Db) : IO Unit := do
  setupTables db
  let c := QOrder.cols
  let lc := QOrderLine.cols

  -- Without explicit `.includeMany` / `.includeRef`, all relation fields on `QOrderSummary` still load
  let allSummaries ← db.queryInto QOrderSummary (
    QOrder.query
      |>.filter c.deletedAt.isNull
      |>.orderBy [c.total.desc]
  )
  let [s0, s1] := allSummaries.toList
    | throw <| IO.userError s!"expected 2 summaries, got {allSummaries.size}"
  assertTrue "summary 0 org" ((s0.org.map (·.name)) == some "Acme")
  assertTrue "summary 0 has 3 lines" (s0.lines.size == 3)
  assertTrue "summary 1 org" ((s1.org.map (·.name)) == some "Beta")
  assertTrue "summary 1 has 1 line" (s1.lines.size == 1)

  -- With `.includeMany` filter/order/limit, child clauses apply orthogonally
  let topSummaries ← db.queryInto QOrderSummary (
    QOrder.query
      |>.filter c.deletedAt.isNull
      |>.includeMany qOrderLinesRel (
        QOrderLine.query
          |>.filter (lc.amount.gte 100)
          |>.orderBy [lc.amount.desc]
          |>.limit 1
      )
      |>.orderBy [c.total.desc]
  )
  let [t0, t1] := topSummaries.toList
    | throw <| IO.userError s!"expected 2 top summaries, got {topSummaries.size}"
  let [t0Line] := t0.lines.toList
    | throw <| IO.userError s!"expected 1 line on t0, got {t0.lines.size}"
  let [t1Line] := t1.lines.toList
    | throw <| IO.userError s!"expected 1 line on t1, got {t1.lines.size}"
  assertTrue "top summary 0 line is Line B" (t0Line.label == "Line B")
  assertTrue "top summary 1 line is Line D" (t1Line.label == "Line D")

  -- Guardrails: reject manual `select` and unknown `include`
  expectThrows "manual select on queryInto" <|
    db.queryInto QOrderBrief (QOrder.query |>.select [QOrder.Field.id])
  expectThrows "unknown include on scalar DTO" <|
    db.queryInto QOrderBrief (QOrder.query |>.includeMany qOrderLinesRel QOrderLine.query)

@[test db "Plan and execute separately."]
public def testPlanAndExecuteSeparately (db : Db) : IO Unit := do
  setupTables db
  let c := QOrder.cols
  let lc := QOrderLine.cols

  -- 1. Pure planning validation errors (no DB call required)
  match (QOrder.query |>.select [QOrder.Field.id]) |>.planModels with
  | .error _ => pure ()
  | .ok _ => throw <| IO.userError "expected planModels to reject partial select"

  match (QOrder.query |>.select [QOrder.Field.id]) |>.planInto QOrderBrief with
  | .error _ => pure ()
  | .ok _ => throw <| IO.userError "expected planInto to reject manual select"

  match (QOrder.query |>.includeMany qOrderLinesRel QOrderLine.query) |>.planInto QOrderBrief with
  | .error _ => pure ()
  | .ok _ => throw <| IO.userError "expected planInto to reject unknown include"

  -- 2. Plan models, inspect SQL + params, then execute on a pool-backed Db
  let modelsPlan ← IO.ofExcept <|
    ((QOrder.query
      |>.filters [c.deletedAt.isNull, c.total.gte 200]
      |>.orderBy [c.total.desc]) |>.planModels)
    |>.mapError IO.userError
  assertTrue "modelsPlan SQL selects from q_orders" (modelsPlan.sql.contains "FROM \"q_orders\"")
  assertTrue "modelsPlan has bound params" (!modelsPlan.params.isEmpty)
  let modelRows ← db.executePlan modelsPlan
  let [m0] := modelRows.toList
    | throw <| IO.userError s!"expected 1 model row, got {modelRows.size}"
  assertTrue "modelsPlan row is ORD-100" (m0.number == some "ORD-100")

  let mappedModelsPlan : QueryPlan (Option String) := (fun m => m.number) <$> modelsPlan
  assertTrue "Functor preserves QueryPlan sql" (mappedModelsPlan.sql == modelsPlan.sql)
  assertTrue "Functor preserves QueryPlan params" (mappedModelsPlan.params == modelsPlan.params)
  assertTrue "Functor preserves QueryPlan includes" (mappedModelsPlan.includes.length == modelsPlan.includes.length)
  let mappedNumbers ← db.executePlan mappedModelsPlan
  assertTrue "Functor maps executed QueryPlan rows" (mappedNumbers == #[some "ORD-100"])

  -- 3. Plan nested DTO, inspect SQL includes join col `orgId`, then execute inside a Db transaction
  let dtoPlan ← IO.ofExcept <|
    ((QOrder.query
      |>.filter c.deletedAt.isNull
      |>.includeMany qOrderLinesRel (
        QOrderLine.query
          |>.filter (lc.amount.gte 100)
          |>.orderBy [lc.amount.desc]
          |>.limit 1
      )
      |>.orderBy [c.total.desc]) |>.planInto QOrderSummary)
    |>.mapError IO.userError
  assertTrue "dtoPlan SQL selects orgId join column" (dtoPlan.sql.contains "\"orgId\"")
  assertTrue "dtoPlan has 2 child split-query plans (org + lines)" (dtoPlan.includes.length == 2)
  assertTrue "dtoPlan.allSql has 3 SQL statements" (dtoPlan.allSql.length == 3)
  assertTrue "dtoPlan formatted output includes q_orgs and q_order_lines"
    ((toString dtoPlan).contains "FROM \"q_orgs\"" && (toString dtoPlan).contains "FROM \"q_order_lines\"")
  match dtoPlan.includes with
  | [orgPlan, linesPlan] =>
    assertTrue "orgPlan has 1 unbound parent-key param" (orgPlan.params == #[none])
    assertTrue "linesPlan has 1 unbound parent-key param followed by static params"
      (linesPlan.params.size == 4 && linesPlan.params[0]! == none && linesPlan.params[1]! == some (.int64 100))
  | _ => throw <| IO.userError "expected 2 child plans on dtoPlan"
  let dtoRows ← db.withTx fun tx => tx.executePlan dtoPlan
  let [d0, d1] := dtoRows.toList
    | throw <| IO.userError s!"expected 2 DTO rows, got {dtoRows.size}"
  assertTrue "dtoPlan d0 org is Acme" ((d0.org.map (·.name)) == some "Acme")
  assertTrue "dtoPlan d0 has 1 line" (d0.lines.size == 1)
  assertTrue "dtoPlan d1 org is Beta" ((d1.org.map (·.name)) == some "Beta")

  -- 4. Plan projections with QueryGraph, inspect root + child split-query SQL, then execute
  let graph ← IO.ofExcept <| (do
    let g := QueryGraph.empty
    let g ← g.addRelation qOrderOrgRel
    g.addRelation qOrderLinesRel) |>.mapError IO.userError
  let projPlan ← IO.ofExcept <|
    ((QOrder.query
      |>.select [QOrder.Field.number]
      |>.filter c.deletedAt.isNull
      |>.includeRef qOrderOrgRel (select := some [QOrg.Field.name])
      |>.includeMany qOrderLinesRel (
        QOrderLine.query
          |>.select [QOrderLine.Field.label]
          |>.limit 1
      )
      |>.orderBy [c.total.desc]) |>.planProjections (graph := graph))
    |>.mapError IO.userError
  assertTrue "projPlan SQL selects orgId for include" (projPlan.sql.contains "\"orgId\"")
  assertTrue "projPlan has 2 child split-query plans" (projPlan.includes.length == 2)
  assertTrue "projPlan child SQL uses ROW_NUMBER for paged lines"
    ((toString projPlan).contains "ROW_NUMBER() OVER")
  let projs ← db.executePlan projPlan
  let [p0, _] := projs.toList
    | throw <| IO.userError s!"expected 2 projections, got {projs.size}"
  assertTrue "projPlan p0.orgId stays absent" p0.orgId.isAbsent

@[db_order (orderCount, totalSum, tiebreaker := [orgId]),
  db_query_ops orgId (eq, any),
  db_query_ops orderCount (eq, gte),
  db_query_ops totalSum (eq, gt, gte, lt, lte),
  db_subquery r#"
    SELECT
      o."orgId" AS "orgId",
      COUNT(*) AS "orderCount",
      COALESCE(SUM(o."total"), 0)::BIGINT AS "totalSum"
    FROM "q_orders" o
    WHERE o."deletedAt" IS NULL
      AND o."orgId" IS NOT NULL
    GROUP BY o."orgId"
  "#]
private structure QOrgOrderTotals where
  orgId : QOrgId
  orderCount : Int64 := 0
  totalSum : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

@[db_relation]
private def qOrgOrderTotalsOrgRel : Relations.Relation QOrgOrderTotals QOrg :=
  { name := "org", cardinality := .optionalOne, includable := true,
    joinColumns := [("orgId", "id")] }

@[db_relation]
private def qOrgTotalsRel : Relations.Relation QOrg QOrgOrderTotals :=
  { name := "totals", cardinality := .optionalOne, includable := true,
    joinColumns := [("id", "orgId")] }

@[projection_of QOrgOrderTotals]
private structure QOrgOrderTotalsDto where
  orgId : QOrgId
  orderCount : Int64
  totalSum : Int64
  org : Option QOrgSummary
  deriving BEq, Repr

@[test db "SQLx subquery-backed Queryable models, projections, DTOs, and relations."]
public def testSqlxSubqueryQueryable (db : Db) : IO Unit := do
  setupTables db
  let acmeId : QOrgId := ⟨⟨"01950000-0000-7000-8000-000000000201"⟩⟩
  let betaId : QOrgId := ⟨⟨"01950000-0000-7000-8000-000000000202"⟩⟩
  let o1 : QOrderId := ⟨⟨"01950000-0000-7000-8000-000000000211"⟩⟩
  let o2 : QOrderId := ⟨⟨"01950000-0000-7000-8000-000000000212"⟩⟩
  let o3 : QOrderId := ⟨⟨"01950000-0000-7000-8000-000000000213"⟩⟩

  discard <| db.execute "DELETE FROM \"q_order_lines\"" #[]
  discard <| db.execute "DELETE FROM \"q_orders\"" #[]
  discard <| db.execute "DELETE FROM \"q_orgs\"" #[]

  discard <| db.execute "INSERT INTO \"q_orgs\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)"
    #[Postgres.toSqlValue acmeId, .text "Acme", Postgres.toSqlValue betaId, .text "Beta"]
  discard <| db.execute "INSERT INTO \"q_orders\" (\"id\", \"orgId\", \"number\", \"total\") VALUES ($1, $2, $3, $4), ($5, $6, $7, $8), ($9, $10, $11, $12)"
    #[Postgres.toSqlValue o1, Postgres.toSqlValue acmeId, .text "ORD-1", .int64 300,
      Postgres.toSqlValue o2, Postgres.toSqlValue acmeId, .text "ORD-2", .int64 200,
      Postgres.toSqlValue o3, Postgres.toSqlValue betaId, .text "ORD-3", .int64 150]

  -- 1. queryModels on subquery
  let sc := QOrgOrderTotals.cols
  let rows ← db.queryModels (
    QOrgOrderTotals.query
      |>.filter (sc.totalSum.gte 100)
      |>.orderBy [sc.totalSum.desc]
  )
  let [r0, r1] := rows.toList
    | throw <| IO.userError s!"expected 2 aggregated org rows, got {rows.size}"
  assertTrue "first is Acme with totalSum 500 and count 2"
    (r0 == { orgId := acmeId, orderCount := 2, totalSum := 500 })
  assertTrue "second is Beta with totalSum 150 and count 1"
    (r1 == { orgId := betaId, orderCount := 1, totalSum := 150 })

  -- 2. queryInto with @[projection_of] + subquery->table relation
  let dtos ← db.queryInto QOrgOrderTotalsDto (
    QOrgOrderTotals.query
      |>.filter (sc.orgId.eq acmeId)
  )
  let [d0] := dtos.toList
    | throw <| IO.userError s!"expected 1 DTO row, got {dtos.size}"
  assertTrue "DTO includes related org"
    (d0 == { orgId := acmeId, orderCount := 2, totalSum := 500, org := some { id := acmeId, name := "Acme" } })

  -- 3. table->subquery include via queryProjections
  let graph ← IO.ofExcept <| (do
    let g := QueryGraph.empty
    let g ← g.addRelation qOrgOrderTotalsOrgRel
    g.addRelation qOrgTotalsRel) |>.mapError IO.userError
  let oc := QOrg.cols
  let orgProjs ← db.queryProjections (
    QOrg.query
      |>.select [QOrg.Field.id, QOrg.Field.name]
      |>.includeRef qOrgTotalsRel (select := some [QOrgOrderTotals.Field.orderCount, QOrgOrderTotals.Field.totalSum])
      |>.orderBy [oc.name.asc]
  ) (graph := graph)
  let [op0, _] := orgProjs.toList
    | throw <| IO.userError s!"expected 2 org projections, got {orgProjs.size}"
  let acmeTotalsJson := (op0.included.find? (·.1 == "totals")).map (·.2)
  assertTrue "Acme projection includes totals"
    (acmeTotalsJson == some (Lean.Json.mkObj [("orderCount", Lean.toJson (2 : Int64)), ("totalSum", Lean.toJson (500 : Int64))]))

end AppFrameTests.Repository.Queryable.SQLx
