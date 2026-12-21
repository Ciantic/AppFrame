module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
public import AppFrame.Postgres
import AppFrame.Repository.Api
import AppFrame.Repository.Queryable.Db
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import AppFrame.Repository.Deleteable.Db
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.CustomPermissions

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Api
open AppFrameTests.Harness

private structure EstateId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure BuildingId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure CpUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure CpEstate where
  id : EstateId
  name : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbDeleteable, BEq, Repr

@[db_query_ops { id : (any, neq), estateId : (eq, any) }]
private structure CpBuilding where
  id : BuildingId
  estateId : EstateId
  name : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbDeleteable, BEq, Repr

private structure CpEstateMember where
  estateId : EstateId
  userId : CpUserId
  deriving DbTable, DbKeys, DbInsertable

private structure CpBuildingMember where
  buildingId : BuildingId
  userId : CpUserId
  deriving DbTable, DbKeys, DbInsertable

private structure UserSession where
  userId : CpUserId
  deriving BEq, Repr

private structure CustomAppState where
  db : AppFrame.Db .postgres
  deriving State.Stateful

private def unauthorizedResp : Api.Response :=
  Api.Response.json (Lean.Json.mkObj [("error", "unauthorized")]) (status := 401)

private def forbiddenResp (msg : String := "forbidden") : Api.Response :=
  Api.Response.json (Lean.Json.mkObj [("error", "forbidden"), ("message", msg)]) (status := 403)

private def authenticateHeader : Api.Middleware CustomAppState (State.WithCtx UserSession CustomAppState) :=
  Api.Middleware.provideExcept (fun _ req => do
    match req.meta "x-user-id" with
    | none => return .error unauthorizedResp
    | some raw =>
      match (Lean.fromJson? (Lean.Json.str raw) : Except String Primitives.UuidV7) with
      | .ok uuid => return .ok { userId := { value := uuid } }
      | .error _ => return .error unauthorizedResp)
    |>.withMeta (fun m => { m with requireAuth := true })

private def dedupIds {α : Type} [BEq α] (xs : Array α) : Array α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc.push x) #[]

private def requireEstateMembers (db : AppFrame.Db .postgres) (userId : CpUserId) (estateIds : Array EstateId) :
    IO (Except Api.Response Unit) := do
  let unique := dedupIds estateIds
  if unique.isEmpty then
    return .ok ()
  let uniqueVal ← IO.ofExcept <| Sql.SqlColumn.encode (b := .postgres) unique
  let rows ← db.query
    "SELECT \"estateId\" FROM \"cp_estate_members\" WHERE \"userId\" = $1 AND \"estateId\" = ANY($2)"
    #[.uuid userId.value.value, uniqueVal]
  let mut allowed : Array EstateId := #[]
  for row in rows do
    match (Sql.SqlRow.get .postgres row "estateId" : Except String EstateId) with
    | .ok eid => allowed := allowed.push eid
    | .error err => throw <| IO.userError err
  for eid in unique do
    if !allowed.contains eid then
      return .error (forbiddenResp s!"not a member of estate {eid.value.value}")
  return .ok ()

private def accessibleBuildingIds (db : AppFrame.Db .postgres) (userId : CpUserId) : IO (Array BuildingId) := do
  let rows ← db.query
    "SELECT b.\"id\" FROM \"cp_buildings\" b
     WHERE EXISTS (SELECT 1 FROM \"cp_building_members\" bm WHERE bm.\"buildingId\" = b.\"id\" AND bm.\"userId\" = $1)
        OR EXISTS (SELECT 1 FROM \"cp_estate_members\" em WHERE em.\"estateId\" = b.\"estateId\" AND em.\"userId\" = $1)"
    #[.uuid userId.value.value]
  let mut ids : Array BuildingId := #[]
  for row in rows do
    match (Sql.SqlRow.get .postgres row "id" : Except String BuildingId) with
    | .ok bid => ids := ids.push bid
    | .error err => throw <| IO.userError err
  return ids

private def requireBuildingAccess (db : AppFrame.Db .postgres) (userId : CpUserId) (buildingIds : Array BuildingId) :
    IO (Except Api.Response Unit) := do
  let unique := dedupIds buildingIds
  if unique.isEmpty then
    return .ok ()
  let uniqueVal ← IO.ofExcept <| Sql.SqlColumn.encode (b := .postgres) unique
  let rows ← db.query
    "SELECT b.\"id\" FROM \"cp_buildings\" b
     WHERE b.\"id\" = ANY($1)
       AND (EXISTS (SELECT 1 FROM \"cp_building_members\" bm WHERE bm.\"buildingId\" = b.\"id\" AND bm.\"userId\" = $2)
         OR EXISTS (SELECT 1 FROM \"cp_estate_members\" em WHERE em.\"estateId\" = b.\"estateId\" AND em.\"userId\" = $2))"
    #[uniqueVal, .uuid userId.value.value]
  let mut allowed : Array BuildingId := #[]
  for row in rows do
    match (Sql.SqlRow.get .postgres row "id" : Except String BuildingId) with
    | .ok bid => allowed := allowed.push bid
    | .error err => throw <| IO.userError err
  for bid in unique do
    if !allowed.contains bid then
      return .error (forbiddenResp s!"cannot access building {bid.value.value}")
  return .ok ()

-- State-driven QueryAuthorizer for CpBuilding:
-- 1. If `estateId` filter is present, require estate membership for every named estateId (`403` otherwise, `400` on invalid filter).
-- 2. Otherwise, scope the query by appending `CpBuilding.cols.id.any allowed`.
private instance {S : Type} [State.FromState S (AppFrame.Db .postgres)] [State.FromState S UserSession] :
    QueryAuthorizer S CpBuilding where
  authorize state ctx := do
    let db : AppFrame.Db .postgres := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    match ctx.query.filterValues EstateId "estateId" with
    | .error err => return .error (Api.Response.badRequestQuery err)
    | .ok (some estateIds) =>
      match ← requireEstateMembers db session.userId estateIds with
      | .ok () => return .ok ctx.query
      | .error resp => return .error resp
    | .ok none =>
      let allowed ← accessibleBuildingIds db session.userId
      let scopedQuery := ctx.query |>.filter (CpBuilding.cols.id.any allowed.toList)
      return .ok scopedQuery

private instance {S : Type} [State.FromState S (AppFrame.Db .postgres)] [State.FromState S UserSession] :
    InsertAuthorizer .postgres S CpBuilding where
  authorize state entries := do
    let db : AppFrame.Db .postgres := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireEstateMembers db session.userId (entries.map (·.estateId))

private instance {S : Type} [State.FromState S (AppFrame.Db .postgres)] [State.FromState S UserSession] :
    PatchAuthorizer .postgres S CpBuilding where
  authorize state entries := do
    let db : AppFrame.Db .postgres := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    match ← requireBuildingAccess db session.userId (entries.map (·.id)) with
    | .error resp => return .error resp
    | .ok () =>
      let movedEstateIds := entries.filterMap fun entry =>
        match entry.estateId with
        | .present eid => some eid
        | .absent => none
      requireEstateMembers db session.userId movedEstateIds

private instance {S : Type} [State.FromState S (AppFrame.Db .postgres)] [State.FromState S UserSession] :
    DeleteAuthorizer .postgres S CpBuilding where
  authorize state entries := do
    let db : AppFrame.Db .postgres := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireBuildingAccess db session.userId (entries.map (·.id))

private def mkUuid (suffix : String) : Primitives.UuidV7 :=
  ⟨s!"01950000-0000-7000-8000-00000002{suffix}"⟩

@[test "Query.filterValues extracts eq/any and rejects or/unsupported ops."]
public def testQueryFilterValues : IO Unit := do
  let e1 : EstateId := ⟨mkUuid "0001"⟩
  let e2 : EstateId := ⟨mkUuid "0002"⟩
  let qNone := CpBuilding.query
  match qNone.filterValues EstateId "estateId" with
  | .ok none => pure ()
  | other => throw <| IO.userError s!"expected ok none, got {reprStr other}"

  let qEq := CpBuilding.query |>.filter (CpBuilding.cols.estateId.eq e1)
  match qEq.filterValues EstateId "estateId" with
  | .ok (some arr) => assertEq "eq filter" arr #[e1]
  | other => throw <| IO.userError s!"expected ok [e1], got {reprStr other}"

  let qAny := CpBuilding.query |>.filter (CpBuilding.cols.estateId.any [e1, e2])
  match qAny.filterValues EstateId "estateId" with
  | .ok (some arr) => assertEq "any filter" arr #[e1, e2]
  | other => throw <| IO.userError s!"expected ok [e1, e2], got {reprStr other}"

  let qNested := CpBuilding.query |>.filter (Filter.and [CpBuilding.cols.estateId.eq e1])
  match qNested.filterValues EstateId "estateId" with
  | .ok (some arr) => assertEq "nested and" arr #[e1]
  | other => throw <| IO.userError s!"expected ok [e1], got {reprStr other}"

  let qOr := CpBuilding.query |>.filter (Filter.or [CpBuilding.cols.estateId.eq e1])
  assertTrue "or filter rejected" (isExceptError (qOr.filterValues EstateId "estateId"))

  let qEmpty := CpBuilding.query |>.filter (CpBuilding.cols.estateId.any [])
  assertTrue "empty any rejected" (isExceptError (qEmpty.filterValues EstateId "estateId"))

  let qWrongOp := CpBuilding.query |>.filter (CpBuilding.cols.id.neq ⟨mkUuid "0003"⟩)
  assertTrue "neq rejected" (isExceptError (qWrongOp.filterValues BuildingId "id"))
where
  isExceptError {ε α : Type} : Except ε α → Bool
    | .error _ => true
    | .ok _ => false

@[test db postgres "Custom state-driven repository permissions without UserService."]
public def testCustomPermissionsDb (db : AppFrame.Db .postgres) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := .postgres) CpEstate,
    Sql.Table.schema (b := .postgres) CpBuilding,
    Sql.Table.schema (b := .postgres) CpEstateMember,
    Sql.Table.schema (b := .postgres) CpBuildingMember
  ]

  let aliceId : CpUserId := ⟨mkUuid "0010"⟩
  let bobId : CpUserId := ⟨mkUuid "0020"⟩
  let estate1 : EstateId := ⟨mkUuid "0101"⟩
  let estate2 : EstateId := ⟨mkUuid "0102"⟩
  let bldg1 : BuildingId := ⟨mkUuid "0201"⟩
  let bldg2 : BuildingId := ⟨mkUuid "0202"⟩
  let bldg3 : BuildingId := ⟨mkUuid "0203"⟩

  let _ ← db.execute "INSERT INTO \"cp_estates\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)"
    #[.uuid estate1.value.value, .text "North", .uuid estate2.value.value, .text "South"]
  let _ ← db.execute "INSERT INTO \"cp_buildings\" (\"id\", \"estateId\", \"name\") VALUES ($1, $2, $3), ($4, $5, $6), ($7, $8, $9)"
    #[.uuid bldg1.value.value, .uuid estate1.value.value, .text "N1", .uuid bldg2.value.value, .uuid estate2.value.value, .text "S1", .uuid bldg3.value.value, .uuid estate2.value.value, .text "S2"]
  -- Alice is member of estate1 and only building bldg2 (in estate2).
  let _ ← db.execute "INSERT INTO \"cp_estate_members\" (\"estateId\", \"userId\") VALUES ($1, $2)"
    #[.uuid estate1.value.value, .uuid aliceId.value.value]
  let _ ← db.execute "INSERT INTO \"cp_building_members\" (\"buildingId\", \"userId\") VALUES ($1, $2)"
    #[.uuid bldg2.value.value, .uuid aliceId.value.value]

  let state : CustomAppState := { db }
  let unwrap {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) : IO (Api.Route SOut SIn) :=
    match r with | .ok x => pure x | .error e => throw <| IO.userError s!"route error: {e}"
  let router : Api.Router CustomAppState :=
    (Api.Router.empty : Api.Router (State.WithCtx UserSession CustomAppState))
      -- Authenticated-only estate creation via publicInsertRoute
      |>.addRoute (← unwrap (publicInsertRoute CpEstate "/api/estates" (database := .single db.target)))
      -- One-off inline closure via authorizeRows on publicDeleteRoute
      |>.addRoute (authorizeRows (← unwrap (publicDeleteRoute CpEstate "/api/estates" (database := .single db.target))) fun st entries => do
        let db : AppFrame.Db .postgres := State.FromState.fromState st
        let sess : UserSession := State.FromState.fromState st
        requireEstateMembers db sess.userId (entries.map (·.id)))
      -- Policy-driven building routes via QueryAuthorizer / InsertAuthorizer / PatchAuthorizer / DeleteAuthorizer
      |>.addRoute (← unwrap (queryRoute CpBuilding "/api/buildings" (database := .single db.target)))
      |>.addRoute (← unwrap (insertRoute CpBuilding "/api/buildings" (database := .single db.target)))
      |>.addRoute (← unwrap (patchRoute CpBuilding "/api/buildings" (database := .single db.target)))
      |>.addRoute (← unwrap (deleteRoute CpBuilding "/api/buildings" (database := .single db.target)))
      |>.withMiddleware authenticateHeader

  let findEp (m p : String) :=
    router.toHttpEndpoints.find? (fun e => e.method == m && e.path == p)

  let some queryEp := findEp "GET" "/api/buildings" | throw <| IO.userError "missing GET /api/buildings"
  let some insertEp := findEp "POST" "/api/buildings" | throw <| IO.userError "missing POST /api/buildings"
  let some patchEp := findEp "PATCH" "/api/buildings" | throw <| IO.userError "missing PATCH /api/buildings"
  let some deleteEp := findEp "DELETE" "/api/buildings" | throw <| IO.userError "missing DELETE /api/buildings"
  let some estateInsertEp := findEp "POST" "/api/estates" | throw <| IO.userError "missing POST /api/estates"
  let some estateDeleteEp := findEp "DELETE" "/api/estates" | throw <| IO.userError "missing DELETE /api/estates"

  -- 1. Unauthenticated -> 401
  let unauthResp ← queryEp.handler state { method := "GET", path := "/api/buildings" }
  assertEq "unauth 401" unauthResp.status 401

  -- 2. Any authenticated user (Bob) can create an estate via publicInsertRoute
  let estate3 : EstateId := ⟨mkUuid "0103"⟩
  let createEstateResp ← estateInsertEp.handler state {
    method := "POST"
    path := "/api/estates"
    headers := #[("x-user-id", bobId.value.value)]
    body := s!"[\{\"id\":\"{estate3.value.value}\",\"name\":\"East\"}]"
  }
  assertEq "bob creates estate" createEstateResp.status 201

  -- Bob cannot delete estate1 (authorizeRows closure) -> 403
  let bobDelEstate ← estateDeleteEp.handler state {
    method := "DELETE"
    path := "/api/estates"
    headers := #[("x-user-id", bobId.value.value)]
    body := s!"[\{\"id\":\"{estate1.value.value}\"}]"
  }
  assertEq "bob delete estate1 403" bobDelEstate.status 403

  -- 3. Unfiltered query for Alice returns scoped buildings (bldg1 via estate1, bldg2 via building membership; NOT bldg3)
  let aliceQueryResp ← queryEp.handler state {
    method := "GET"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
  }
  assertEq "alice unfiltered query 200" aliceQueryResp.status 200
  let .ok aliceRows := (Lean.Json.parse aliceQueryResp.body >>= Lean.fromJson? : Except String (Array Lean.Json))
    | throw <| IO.userError s!"bad json: {aliceQueryResp.body}"
  assertEq "alice sees 2 buildings" aliceRows.size 2

  -- 4. Explicit estateId filter on estate2 -> 403 (Alice is not an estate2 member)
  let aliceEstate2Resp ← queryEp.handler state {
    method := "GET"
    path := "/api/buildings"
    query := s!"q=\{\"filters\":\{\"estateId\":\"{estate2.value.value}\"}}"
    headers := #[("x-user-id", aliceId.value.value)]
  }
  assertEq "alice estate2 filter 403" aliceEstate2Resp.status 403

  -- 5. Filter under `or` -> 400
  let aliceOrResp ← queryEp.handler state {
    method := "GET"
    path := "/api/buildings"
    query := s!"q=\{\"filters\":\{\"or\":[\{\"estateId\":\"{estate1.value.value}\"}]}}"
    headers := #[("x-user-id", aliceId.value.value)]
  }
  assertEq "or filter 400" aliceOrResp.status 400

  -- 6. Insert building in estate1 succeeds; in estate2 fails with 403
  let bldg4 : BuildingId := ⟨mkUuid "0204"⟩
  let insOk ← insertEp.handler state {
    method := "POST"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg4.value.value}\",\"estateId\":\"{estate1.value.value}\",\"name\":\"N2\"}]"
  }
  assertEq "alice insert in estate1 201" insOk.status 201

  let bldg5 : BuildingId := ⟨mkUuid "0205"⟩
  let insForbid ← insertEp.handler state {
    method := "POST"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg5.value.value}\",\"estateId\":\"{estate2.value.value}\",\"name\":\"S3\"}]"
  }
  assertEq "alice insert in estate2 403" insForbid.status 403

  -- 7. Patch building bldg2 (building member) succeeds for name, but moving to estate2 fails 403
  let patOk ← patchEp.handler state {
    method := "PATCH"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg2.value.value}\",\"name\":\"S1-renamed\"}]"
  }
  assertEq "alice patch bldg2 200" patOk.status 200

  let patMoveForbid ← patchEp.handler state {
    method := "PATCH"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg2.value.value}\",\"estateId\":\"{estate2.value.value}\"}]"
  }
  assertEq "alice move bldg2 to estate2 403" patMoveForbid.status 403

  -- 8. Delete bldg3 (no access) -> 403; delete bldg4 (estate1 member) -> 200
  let delForbid ← deleteEp.handler state {
    method := "DELETE"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg3.value.value}\"}]"
  }
  assertEq "alice delete bldg3 403" delForbid.status 403

  let delOk ← deleteEp.handler state {
    method := "DELETE"
    path := "/api/buildings"
    headers := #[("x-user-id", aliceId.value.value)]
    body := s!"[\{\"id\":\"{bldg4.value.value}\"}]"
  }
  assertEq "alice delete bldg4 200" delOk.status 200

end AppFrameTests.Repository.CustomPermissions