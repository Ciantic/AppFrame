module

public import Lean.Data.Json
public import AppFrame.State
public import AppFrame.HTTP
public import AppFrame.SQLx
public import AppFrame.Repository.HTTP
public import ExampleCustomRepositoryPermissions.Models
public import ExampleCustomRepositoryPermissions.Auth

namespace ExampleCustomRepositoryPermissions

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable

/-- Typed HTTP error returned when a caller lacks access to an estate or building (`403 Forbidden`). -/
@[http_error forbidden 403]
public inductive ForbiddenError where
  | forbidden (message : String)
  deriving Repr, BEq, HTTP.HttpError

public def forbiddenResp (msg : String) : HTTP.Response :=
  HTTP.HttpError.toResponse (ForbiddenError.forbidden msg)

private def dedupIds {α : Type} [BEq α] (xs : Array α) : Array α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc.push x) #[]

public def requireEstateMembers (db : SQLx.Db) (userId : UserId) (estateIds : Array EstateId) :
    IO (Except HTTP.Response Unit) := do
  let unique := dedupIds estateIds
  if unique.isEmpty then
    return .ok ()
  let rows ← db.query
    "SELECT \"estateId\" FROM \"estate_members\" WHERE \"userId\" = $1 AND \"estateId\" = ANY($2)"
    #[userId, unique]
  let mut allowed : Array EstateId := #[]
  for row in rows do
    match (row.get "estateId" : Except String EstateId) with
    | .ok eid => allowed := allowed.push eid
    | .error err => throw <| IO.userError err
  for eid in unique do
    if !allowed.contains eid then
      return .error (forbiddenResp s!"not a member of estate {eid.value.value}")
  return .ok ()

public def accessibleEstateIds (db : SQLx.Db) (userId : UserId) : IO (Array EstateId) := do
  let rows ← db.query
    "SELECT \"estateId\" FROM \"estate_members\" WHERE \"userId\" = $1"
    #[userId]
  let mut ids : Array EstateId := #[]
  for row in rows do
    match (row.get "estateId" : Except String EstateId) with
    | .ok eid => ids := ids.push eid
    | .error err => throw <| IO.userError err
  return ids

public def accessibleBuildingIds (db : SQLx.Db) (userId : UserId) : IO (Array BuildingId) := do
  let rows ← db.query
    "SELECT b.\"id\" FROM \"buildings\" b
     WHERE EXISTS (SELECT 1 FROM \"building_members\" bm WHERE bm.\"buildingId\" = b.\"id\" AND bm.\"userId\" = $1)
        OR EXISTS (SELECT 1 FROM \"estate_members\" em WHERE em.\"estateId\" = b.\"estateId\" AND em.\"userId\" = $1)"
    #[userId]
  let mut ids : Array BuildingId := #[]
  for row in rows do
    match (row.get "id" : Except String BuildingId) with
    | .ok bid => ids := ids.push bid
    | .error err => throw <| IO.userError err
  return ids

public def requireBuildingAccess (db : SQLx.Db) (userId : UserId) (buildingIds : Array BuildingId) :
    IO (Except HTTP.Response Unit) := do
  let unique := dedupIds buildingIds
  if unique.isEmpty then
    return .ok ()
  let rows ← db.query
    "SELECT b.\"id\" FROM \"buildings\" b
     WHERE b.\"id\" = ANY($1)
       AND (EXISTS (SELECT 1 FROM \"building_members\" bm WHERE bm.\"buildingId\" = b.\"id\" AND bm.\"userId\" = $2)
         OR EXISTS (SELECT 1 FROM \"estate_members\" em WHERE em.\"estateId\" = b.\"estateId\" AND em.\"userId\" = $2))"
    #[unique, userId]
  let mut allowed : Array BuildingId := #[]
  for row in rows do
    match (row.get "id" : Except String BuildingId) with
    | .ok bid => allowed := allowed.push bid
    | .error err => throw <| IO.userError err
  for bid in unique do
    if !allowed.contains bid then
      return .error (forbiddenResp s!"cannot access building {bid.value.value}")
  return .ok ()

public def withForbiddenMeta (m : HTTP.RouteMeta) : HTTP.RouteMeta :=
  m.addErrors (HTTP.HttpError.errorSpecs ForbiddenError)

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    QueryAuthorizer S Estate where
  authorize state ctx := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    match ctx.query.filterValues EstateId "id" with
    | .error err => return .error (HTTP.Response.badRequestQuery err)
    | .ok (some estateIds) =>
      match ← requireEstateMembers db session.userId estateIds with
      | .ok () => return .ok ctx.query
      | .error resp => return .error resp
    | .ok none =>
      let allowed ← accessibleEstateIds db session.userId
      if allowed.isEmpty then
        return .error (HTTP.Response.json ([] : List Lean.Json))
      return .ok (ctx.query |>.filter (Estate.cols.id.any allowed.toList))
  updateMeta _ := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    PatchAuthorizer S Estate where
  authorize state entries := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireEstateMembers db session.userId (entries.map (·.id))
  updateMeta := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    DeleteAuthorizer S Estate where
  authorize state entries := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireEstateMembers db session.userId (entries.map (·.id))
  updateMeta := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    QueryAuthorizer S Building where
  authorize state ctx := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    match ctx.query.filterValues EstateId "estateId" with
    | .error err => return .error (HTTP.Response.badRequestQuery err)
    | .ok (some estateIds) =>
      match ← requireEstateMembers db session.userId estateIds with
      | .ok () => return .ok ctx.query
      | .error resp => return .error resp
    | .ok none =>
      let allowed ← accessibleBuildingIds db session.userId
      if allowed.isEmpty then
        return .error (HTTP.Response.json ([] : List Lean.Json))
      return .ok (ctx.query |>.filter (Building.cols.id.any allowed.toList))
  updateMeta _ := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    InsertAuthorizer S Building where
  authorize state entries := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireEstateMembers db session.userId (entries.map (·.estateId))
  updateMeta := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    PatchAuthorizer S Building where
  authorize state entries := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    match ← requireBuildingAccess db session.userId (entries.map (·.id)) with
    | .error resp => return .error resp
    | .ok () =>
      let movedEstateIds := entries.filterMap fun entry =>
        match entry.estateId with
        | .present eid => some eid
        | .absent => none
      requireEstateMembers db session.userId movedEstateIds
  updateMeta := withForbiddenMeta

public instance {S : Type} [State.FromState S SQLx.Db] [State.FromState S UserSession] :
    DeleteAuthorizer S Building where
  authorize state entries := do
    let db : SQLx.Db := State.FromState.fromState state
    let session : UserSession := State.FromState.fromState state
    requireBuildingAccess db session.userId (entries.map (·.id))
  updateMeta := withForbiddenMeta

end ExampleCustomRepositoryPermissions