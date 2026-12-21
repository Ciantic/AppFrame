module

public meta import Lean
public import Lean.Data.Json
public import Std.Data.HashMap
public import Std.Data.HashSet
public import AppFrame.State.Core
public import AppFrame.Api
public import AppFrame.Database.Deriving
meta import AppFrame.Api.Attributes

namespace AppFrame.Batching

meta initialize
  AppFrame.Api.registerTransactionalCheck fun argTys => do
    let mut keys := []
    for argTy in argTys do
      let ty ← Lean.Meta.whnf argTy
      if ty.isAppOfArity ``AppFrame.DbFor 2 then
        let schema ← Lean.Meta.whnf ty.getAppArgs[1]!
        let .const key _ := schema.getAppFn
          | throwError "expected a named opaque service schema for DbFor"
        keys := key :: keys
      else if ty.isAppOfArity ``AppFrame.Db 1 then
        keys := ``AppFrame.Db :: keys
    return keys

/-- Configuration for batch execution limits. -/
public structure BatchOptions where
  maxOperations : Nat := 100
  maxTransactionDepth : Nat := 8
  deriving Repr, BEq, Inhabited

/-- An entry in a `POST /api/batch` request array: either a single operation request
or a transactional group of child operations. -/
public inductive BatchEntry where
  | request
      (id : Option String := none)
      (operationId : String)
      (query : String := "")
      (body : Option Lean.Json := none)
  | transaction
      (id : Option String := none)
      (abortParentOnFailure : Bool := false)
      (operations : Array BatchEntry)
  deriving BEq, Inhabited

private def optField? (j : Lean.Json) (key : String) : Option Lean.Json :=
  match j.getObjVal? key with
  | .ok .null => none
  | .ok v => some v
  | .error _ => none

private def hasNonNullField (j : Lean.Json) (key : String) : Bool :=
  (optField? j key).isSome

private def optStrField? (j : Lean.Json) (key : String) : Except String (Option String) := do
  match optField? j key with
  | none => return none
  | some v =>
    let s ← Lean.fromJson? (α := String) v
    return some s

private def optBoolField (j : Lean.Json) (key : String) (default : Bool) : Except String Bool := do
  match optField? j key with
  | none => return default
  | some v => Lean.fromJson? (α := Bool) v

private def stripLeadingQuestion (q : String) : String :=
  if q.startsWith "?" then q.drop 1 |>.toString else q

public partial def parseBatchEntry (j : Lean.Json) : Except String BatchEntry := do
  let _ ← j.getObj?
  let id? ← optStrField? j "id"
  let kindStr := (← optStrField? j "kind") |>.getD "request" |>.toLower
  match kindStr with
  | "request" =>
    if hasNonNullField j "operations" then
      throw "Request entries cannot specify 'operations'. Set kind to 'transaction' for a transaction group."
    let opId ← match ← optStrField? j "operationId" with
      | some s =>
        if s.trimAscii.toString.isEmpty then
          throw "Request entries must specify a non-empty 'operationId'."
        else
          pure s
      | none => throw "Request entries must specify 'operationId'."
    let query := (← optStrField? j "query") |>.getD "" |> stripLeadingQuestion
    let body := optField? j "body"
    return .request id? opId query body
  | "transaction" =>
    if hasNonNullField j "operationId" || hasNonNullField j "query" || hasNonNullField j "body" then
      throw "Transaction entries cannot specify 'operationId', 'query', or 'body'."
    let abortParentOnFailure ← optBoolField j "abortParentOnFailure" false
    let opsJson ← match optField? j "operations" with
      | some (.arr arr) => pure arr
      | some _ => throw "Transaction 'operations' must be a JSON array."
      | none => throw "Transaction entries must specify 'operations'."
    let ops ← opsJson.mapM parseBatchEntry
    return .transaction id? abortParentOnFailure ops
  | other =>
    throw s!"Unsupported batch entry kind '{other}'. Allowed values: 'request', 'transaction'."

public instance : Lean.FromJson BatchEntry where
  fromJson? := parseBatchEntry

/-- Result of a single `BatchEntry` in a `POST /api/batch` response array. -/
public inductive BatchEntryResult where
  | request
      (id : Option String := none)
      (status : UInt16)
      (body : Option Lean.Json := none)
  | transaction
      (id : Option String := none)
      (committed : Bool)
      (results : Array BatchEntryResult)
  deriving BEq, Inhabited

public partial def encodeBatchEntryResult : BatchEntryResult → Lean.Json
  | .request id? status body? =>
    let fields : List (String × Lean.Json) :=
      (match id? with | some id => [("id", Lean.Json.str id)] | none => []) ++
      [("kind", Lean.Json.str "request"), ("status", Lean.toJson status.toNat)] ++
      (match body? with | some b => [("body", b)] | none => [])
    Lean.Json.mkObj fields
  | .transaction id? committed results =>
    let fields : List (String × Lean.Json) :=
      (match id? with | some id => [("id", Lean.Json.str id)] | none => []) ++
      [("kind", Lean.Json.str "transaction"),
       ("committed", Lean.Json.bool committed),
       ("results", Lean.Json.arr (results.map encodeBatchEntryResult))]
    Lean.Json.mkObj fields

public instance : Lean.ToJson BatchEntryResult where
  toJson := encodeBatchEntryResult

/-- Executor for `POST /api/batch` dispatching sub-requests by `operationId` and managing
database transactions and savepoints via `AppFrame.Db` and `State.SetState`. -/
public structure BatchExecutor (S : Type) where
  private routesByOpId : Std.HashMap String (AppFrame.Api.Route S S)
  options : BatchOptions := {}

/-- Build a `BatchExecutor` from registered routes, rejecting duplicate `operationId`s. -/
public def BatchExecutor.build {S : Type} (routes : Array (AppFrame.Api.Route S S))
    (options : BatchOptions := {}) : Except String (BatchExecutor S) := do
  let mut map : Std.HashMap String (AppFrame.Api.Route S S) := {}
  for route in routes do
    let opId := route.operationId
    if map.contains opId then
      throw s!"Duplicate route operationId '{opId}'"
    map := map.insert opId route
  return { routesByOpId := map, options }

private structure ValidateState (S : Type) where
  current : Option (DatabaseSlot S) := none
  owners : Array (DatabaseSlot S) := #[]
  seenIds : Std.HashSet String := {}
  leafCount : Nat := 0

private partial def validateEntries {S : Type} [DatabaseState S] (exec : BatchExecutor S)
    (entries : Array BatchEntry) (depth : Nat) (st : ValidateState S) : Except String (ValidateState S) := do
  let mut cur := st
  for entry in entries do
    match entry with
    | .request id? opId _ _ =>
      if let some id := id? then
        if !id.trimAscii.toString.isEmpty then
          if cur.seenIds.contains id then
            throw s!"Duplicate entry id '{id}'."
          cur := { cur with seenIds := cur.seenIds.insert id }
      let nextCount := cur.leafCount + 1
      if nextCount > exec.options.maxOperations then
        throw s!"A batch may contain at most {exec.options.maxOperations} operations."
      cur := { cur with leafCount := nextCount }
      let some route := exec.routesByOpId.get? opId
        | throw s!"Unknown operationId '{opId}'."
      if !route.metadata.batchable then
        throw s!"Operation '{opId}' cannot be called inside a batch."
      if depth > 0 && !route.metadata.transactional then
        throw s!"Operation '{opId}' is not transactional and cannot be called inside a transaction block."
      if depth > 0 then
        for key in route.metadata.databaseKeys do
          let some slot := (DatabaseState.slots (S := S)).find? (·.keys.contains key)
            | throw s!"Operation '{opId}' has no database binding for {key}."
          if let some prev := cur.current then
            unless prev.name == slot.name do
              throw s!"Transaction spans databases '{prev.name}' and '{slot.name}' at '{opId}'."
          cur := { cur with current := some slot }
    | .transaction id? _ ops =>
      if let some id := id? then
        if !id.trimAscii.toString.isEmpty then
          if cur.seenIds.contains id then
            throw s!"Duplicate entry id '{id}'."
          cur := { cur with seenIds := cur.seenIds.insert id }
      if ops.isEmpty then
        throw "Transaction entries must contain at least one operation."
      let nextDepth := depth + 1
      if nextDepth > exec.options.maxTransactionDepth then
        throw s!"Transaction nesting depth exceeds the maximum of {exec.options.maxTransactionDepth}."
      cur ← validateEntries exec ops nextDepth cur
      if depth == 0 then
        let some owner := cur.current | throw "Transaction has no database dependency."
        cur := { cur with current := none, owners := cur.owners.push owner }
  return cur

/-- Resolve all outer blocks before executing even the first standalone request. -/
private def plan {S : Type} [DatabaseState S] (exec : BatchExecutor S)
    (entries : Array BatchEntry) : Except String (Array (DatabaseSlot S)) := do
  if entries.isEmpty then
    throw "At least one batch entry is required."
  return (← validateEntries exec entries 0 {}).owners

public def BatchExecutor.validate {S : Type} [DatabaseState S] (exec : BatchExecutor S)
    (entries : Array BatchEntry) : Except String Unit := do
  discard <| plan exec entries

private def excludedSubRequestHeader (name : String) : Bool :=
  let lower := name.toLower
  lower == "content-type" ||
  lower == "content-length" ||
  lower == "transfer-encoding" ||
  lower == "host" ||
  lower == "accept"

private def buildSubRequest (outerReq : AppFrame.Api.Request)
    (opId : String) (query : String) (body? : Option Lean.Json) : AppFrame.Api.Request :=
  let forwarded := outerReq.metadata.filter fun (k, _) => !excludedSubRequestHeader k
  let metadata := forwarded.push ("accept", "application/json")
  let body : AppFrame.Api.BodyContent := match body? with
    | some j => .json j
    | none => .empty
  { operationId := some opId
    metadata
    query := AppFrame.Api.parseQueryString query
    body
    http? := none }

private def decodeResponseBody (res : AppFrame.Api.Response) : Option Lean.Json :=
  match res.body with
  | .empty => none
  | .json j => some j
  | .text s => some (.str s)

private def responseStatus (res : AppFrame.Api.Response) : UInt16 :=
  (res.http?.map (·.status)).getD (if res.ok then 200 else 400)

private def executeOperation {S : Type} (exec : BatchExecutor S)
    (outerReq : AppFrame.Api.Request) (state : S)
    (id? : Option String) (opId query : String) (body? : Option Lean.Json) : IO BatchEntryResult := do
  let some route := exec.routesByOpId.get? opId
    | return .request id? 400 (some (AppFrame.Api.JsonErrorResponse.mk "invalid_batch" s!"Unknown operationId '{opId}'." |> Lean.toJson))
  let subReq := buildSubRequest outerReq opId query body?
  try
    let res ← route.toHandler state subReq
    return .request id? (responseStatus res) (decodeResponseBody res)
  catch e =>
    let errJson := AppFrame.Api.JsonErrorResponse.mk "internal_error" (toString e) |> Lean.toJson
    return .request id? 500 (some errJson)

private partial def executeTransaction {S : Type} (owner : DatabaseSlot S)
    (exec : BatchExecutor S) (outerReq : AppFrame.Api.Request) (state : S)
    (id? : Option String) (ops : Array BatchEntry) : IO (BatchEntryResult × Bool) := do
  let anyDb := owner.get state
  anyDb.db.withTxIf fun activeTx => do
    let txState ← owner.replace state ⟨anyDb.backend, activeTx⟩
    let mut results : Array BatchEntryResult := Array.mkEmpty ops.size
    let mut failed := false
    for child in ops do
      match child with
      | .transaction childId? abortParentOnFailure childOps =>
        let (nestedRes, nestedFailed) ← executeTransaction owner exec outerReq txState childId? childOps
        results := results.push nestedRes
        if nestedFailed && abortParentOnFailure then
          failed := true
          break
      | .request childId? opId query body? =>
        let res ← executeOperation exec outerReq txState childId? opId query body?
        results := results.push res
        match res with
        | .request _ status _ =>
          if status >= 400 then
            failed := true
            break
        | .transaction _ _ _ => pure ()
    let committed := !failed
    return (committed, (.transaction id? committed results, failed))

/-- Validate and execute a batch of entries sequentially against `state`. -/
public def BatchExecutor.execute {S : Type}
    [DatabaseState S]
    (exec : BatchExecutor S) (outerReq : AppFrame.Api.Request) (state : S)
    (entries : Array BatchEntry) : IO (Except String (Array BatchEntryResult)) := do
  let owners ← match plan exec entries with
    | .error err => return .error err
    | .ok owners => pure owners
  let mut remaining := owners.toList
  let mut results : Array BatchEntryResult := Array.mkEmpty entries.size
  for entry in entries do
    match entry with
    | .transaction id? _ ops =>
      let owner :: rest := remaining | unreachable!
      remaining := rest
      let (txRes, _) ← executeTransaction owner exec outerReq state id? ops
      results := results.push txRes
    | .request id? opId query body? =>
      let res ← executeOperation exec outerReq state id? opId query body?
      results := results.push res
  return .ok results

/-- Build the `POST <path>` `Api.Route S S` (marked non-batchable and non-transactional). -/
public def BatchExecutor.toRoute {S : Type}
    [DatabaseState S]
    (exec : BatchExecutor S) (path : String) : AppFrame.Api.Route S S :=
  { operationId := "batch"
    http? := some { method := "POST", path }
    middleware := AppFrame.Api.Middleware.id
    handle := fun state req => do
      let entries ← match (req.json : Except String (Array BatchEntry)) with
        | .error err =>
          return AppFrame.Api.Response.badRequestJson err
        | .ok entries => pure entries
      match ← exec.execute req state entries with
      | .error err =>
        return AppFrame.Api.JsonErrorResponse.mk "invalid_batch" err
          |> AppFrame.Api.Response.json (status := 400)
      | .ok results =>
        return AppFrame.Api.Response.json results
    metadata := {
      batchable := false
      transactional := false
    } }

/-- Register a `POST <path>` batch endpoint on `router` for all currently registered routes.
Throws if any registered routes have duplicate `operationId`s. -/
public def _root_.AppFrame.Api.Router.withBatching {S : Type}
    [DatabaseState S]
    (router : AppFrame.Api.Router S)
    (path : String)
    (options : BatchOptions := {}) : IO (AppFrame.Api.Router S) := do
  match BatchExecutor.build router.routes options with
  | .error err => throw <| IO.userError err
  | .ok exec => return router.addRoute (exec.toRoute path)

end AppFrame.Batching
