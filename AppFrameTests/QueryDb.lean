module

import AppFrame
public import AppFrame.SQLx.Core
import AppFrame.Query.SQLx
public import AppFrameTests.Harness

namespace AppFrameTests.QueryDb

open AppFrame
open AppFrame.Query
open AppFrame.SQLx
open AppFrameTests.Harness

private structure QOrgId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QOrderId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QOrderLineId where
  value : Primitives.Uuid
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

private def qOrderOrgRel : Relations.Relation QOrder QOrg :=
  { name := "org", cardinality := .optionalOne, includable := true,
    joinColumns := [("orgId", "id")] }

private def qOrderLinesRel : Relations.Relation QOrder QOrderLine :=
  { name := "lines", cardinality := .many, includable := true,
    joinColumns := [("id", "orderId")] }

private def setupTables (pool : Pool) : IO Unit := do
  discard <| pool.execute "DROP TABLE IF EXISTS \"q_order_lines\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"q_orders\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"q_orgs\" CASCADE"
  discard <| pool.execute
    "CREATE TABLE \"q_orgs\" (\"id\" uuid PRIMARY KEY, \"name\" text NOT NULL)"
  discard <| pool.execute
    "CREATE TABLE \"q_orders\" (
      \"id\" uuid PRIMARY KEY,
      \"orgId\" uuid NULL REFERENCES \"q_orgs\"(\"id\"),
      \"number\" text NULL,
      \"total\" int8 NOT NULL,
      \"tags\" text[] NOT NULL DEFAULT '{}'::text[],
      \"deletedAt\" timestamptz NULL
    )"
  discard <| pool.execute
    "CREATE TABLE \"q_order_lines\" (
      \"id\" uuid PRIMARY KEY,
      \"orderId\" uuid NOT NULL REFERENCES \"q_orders\"(\"id\"),
      \"label\" text NOT NULL,
      \"amount\" int8 NOT NULL
    )"

  let org1 := "01950000-0000-7000-8000-000000000011"
  let org2 := "01950000-0000-7000-8000-000000000012"
  discard <| pool.execute "INSERT INTO \"q_orgs\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)"
    #[.uuid org1, .text "Acme", .uuid org2, .text "Beta"]

  let ord1 := "01950000-0000-7000-8000-000000000101"
  let ord2 := "01950000-0000-7000-8000-000000000102"
  let ord3 := "01950000-0000-7000-8000-000000000103"
  discard <| pool.execute
    "INSERT INTO \"q_orders\" (\"id\", \"orgId\", \"number\", \"total\", \"tags\", \"deletedAt\") VALUES
      ($1, $2, 'ORD-100', 300, ARRAY['vip','eu'], NULL),
      ($3, $4, NULL, 150, ARRAY['retail'], NULL),
      ($5, NULL, 'ORD-999', 500, ARRAY['vip'], '2026-01-01T00:00:00Z')"
    #[.uuid ord1, .uuid org1, .uuid ord2, .uuid org2, .uuid ord3]

  discard <| pool.execute
    "INSERT INTO \"q_order_lines\" (\"id\", \"orderId\", \"label\", \"amount\") VALUES
      ('01950000-0000-7000-8000-000000001001', $1, 'Line A', 100),
      ('01950000-0000-7000-8000-000000001002', $1, 'Line B', 200),
      ('01950000-0000-7000-8000-000000001003', $1, 'Line C', 50),
      ('01950000-0000-7000-8000-000000001004', $2, 'Line D', 150)"
    #[.uuid ord1, .uuid ord2]

private def testQueryModelsAndOperators (pool : Pool) : IO Unit := do
  setupTables pool
  let c := QOrder.cols
  let rows ← pool.queryModels (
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

  let overlapRows ← pool.queryModels (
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

private def testSplitQueryIncludesAndProjections (pool : Pool) : IO Unit := do
  setupTables pool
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

  let projs ← pool.queryProjections q graph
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

public def dbSuite (pool : Pool) : TestSuite :=
  { name := "QueryDb"
    isDb := true
    cases := [
      { name := "queryModelsAndOperators", run := testQueryModelsAndOperators pool },
      { name := "splitQueryIncludesAndProjections", run := testSplitQueryIncludesAndProjections pool }
    ] }

end AppFrameTests.QueryDb
