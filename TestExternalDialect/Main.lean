module

meta import Lean
import AppFrame
import AppFrame.Repository.Api
import AppFrame.Batching

open AppFrame AppFrame.Sql AppFrame.Repository AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable AppFrame.Repository.Patchable AppFrame.Repository.Mergeable AppFrame.Repository.Deleteable

run_cmd do
  let env ← Lean.getEnv
  for name in [`AppFrame.Sql.Dialect.postgres, `AppFrame.Sql.Dialect.sqlite, `AppFrame.SQLx.withPool] do
    if env.contains name then throwError "Unexpected built-in dependency {name}"

private def token : IO String := pure "generated"

private def probe : Backend := ⟨"probe"⟩

private instance : SqlColumn probe String where
  storage := .ok { ddlType := "TEXT" }
  encode s := .ok (.text s)
  decode
    | .text s => .ok s
    | other => .error s!"expected text, got {repr other}"

@[db_default (label := byBackend (probe := app token))]
private structure Note where
  id : String
  label : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable

@[db_subquery (reads := [Note], probe := "READ notes")]
private structure Summary where
  id : String
  deriving Payload, DbQueryable

private def relation : Relations.Relation Note Summary :=
  { name := "summaries", cardinality := .many, includable := true, joinColumns := [("id", "id")] }

private def sourceName : QuerySource → Except PlanError String
  | .table schema _ => .ok s!"READ {schema.name}"
  | .subquery name sql _ _ => match sql.forBackend probe with
    | some text => .ok text
    | none => .error (.missingSubqueryVariant probe name)

/-- A tiny command language understood only by this test driver. -/
private def dialect : Dialect probe where
  bindBudget := 8
  encodeTimestamp ts := .ok (.timestamp s!"{ts.toSecondsSinceUnixEpoch}")
  encodeUuid s := .uuid s
  emitSchemaStatements tables := .ok (tables.map fun t => s!"DEFINE {t.name}")
  emitSchema tables := .ok ("\n".intercalate (tables.map fun t => s!"DEFINE {t.name}"))
  validateQuerySource source _ := discard (sourceName source)
  renderSelect _ source _ _ _ _ _ := do
    return { sql := ← sourceName source }
  childPlanner _ path source _ _ _ _ _ _ := do
    let sql ← sourceName source
    return {
      path
      tableName := source.name
      sqlTemplate := sql
      instantiate := fun keys => .ok #[{ sql, binds := keys.flatten.map Bind.const }]
    }
  compileInsert _ input rows := do
    let some spec := input.columns[1]? | throw (.sqlError "missing label")
    let some (.value src) := spec.defaultSpec.bind (·.resolveFor probe)
      | throw (.sqlError "missing default")
    let some (some id) := rows[0]?.bind (·.cells[0]?) | throw (.sqlError "missing id")
    return {
      slots := #[{ rowIndex := 0, colIndex := spec.colIndex, modelName := input.entityName,
                   fieldName := spec.name, source := src }]
      steps := #[.statement { sql := "ADD", binds := #[.const id, .slot 0] }]
    }
  compilePatch _ _ rows := .ok { steps := #[.statement { sql := "CHANGE", binds := (rows[0]?.map (·.pk) |>.getD #[]).map Bind.const }] }
  compileMerge _ _ _ := .ok { steps := #[.statement { sql := "UPSERT" }
    (tag? := some { column := Mergeable.mergeActionCol, value := .text "INSERT" })] }
  compileDelete _ _ _ := .ok { steps := #[.statement { sql := "REMOVE" }] }

private def makeDriver (events : IO.Ref (Array String)) : Driver :=
  let record := fun s => events.modify (·.push s)
  let session : Session := {
    query := fun sql params => do
      record sql
      if sql == "ADD" && params != #[.text "a", .text "generated"] then
        throw (IO.userError "default did not resolve")
      return .ok #[{ columns := #[("id", .text "a"), ("label", .text "generated")] }]
    execute := fun _ _ => pure (.ok 0)
  }
  let control := fun name => do record name; pure (.ok ())
  { toSession := session
    beginTx := do
      record "begin"
      return .ok {
        toSession := session
        commit := control "commit"
        rollback := control "rollback"
        savepoint := fun _ => control "save"
        release := fun _ => control "release"
        rollbackTo := fun _ => control "undo"
      } }

private def otherBackend : Backend := ⟨"other"⟩

private def otherDialect : Dialect otherBackend where
  bindBudget := dialect.bindBudget
  encodeTimestamp := dialect.encodeTimestamp
  encodeUuid := dialect.encodeUuid
  emitSchemaStatements := dialect.emitSchemaStatements
  emitSchema := dialect.emitSchema
  validateQuerySource := dialect.validateQuerySource
  renderSelect := dialect.renderSelect
  childPlanner := dialect.childPlanner
  compileInsert := dialect.compileInsert
  compilePatch := dialect.compilePatch
  compileMerge := dialect.compileMerge
  compileDelete := dialect.compileDelete

private instance : DatabaseState (Db probe) := .single (b := probe) _

public def main : IO Unit := do
  let events ← IO.mkRef #[]
  let db := Db.ofDriver dialect (makeDriver events)
  let schema ← IO.ofExcept (Planning.emitSchema dialect [Table.schema (b := probe) Note])
  unless schema == "DEFINE notes" do throw (IO.userError schema)
  let q := Note.query |>.includeMany relation Summary.query
  let plan ← IO.ofExcept (q.planProjections dialect (graph := QueryGraph.empty.addEdge (b := probe) relation))
  let projections ← db.executePlan plan
  unless projections.size == 1 && (← events.get) == #["READ notes", "READ notes"] do
    throw (IO.userError "split query failed")
  let other := Db.ofDriver otherDialect (makeDriver events)
  let rejected ← try
    discard (other.executePlan plan)
    pure false
  catch _ => pure true
  unless rejected && (← events.get).size == 2 do throw (IO.userError "wrong target")
  let ins0 : Note.Insert := { id := "a" }
  let insert ← IO.ofExcept (Planning.planInsert (M := Note) (target := dialect) #[ins0])
  let .error (.planError (.targetMismatch _ _)) ← other.executeInsertPlan insert
    | throw (IO.userError "wrong write target accepted")
  unless (← events.get).size == 2 do throw (IO.userError "driver called on mismatch")
  events.set #[]
  discard <| IO.ofExcept (← db.insert (M := Note) #[{ id := "a" }])
  discard <| IO.ofExcept (← db.patch (M := Note) #[{ id := "a", label := "new" }])
  discard <| IO.ofExcept (← db.merge (M := Note) #[{ id := "a", label := "new" }])
  discard <| IO.ofExcept (← db.delete (M := Note) #[{ id := "a" }])
  unless (← events.get) == #["begin", "ADD", "commit", "begin", "CHANGE", "commit",
      "begin", "UPSERT", "commit", "begin", "REMOVE", "commit"] do
    throw (IO.userError "unexpected write commands")
  let route ← IO.ofExcept (Repository.Api.publicQueryRoute Note "/notes" (S := Db probe) (database := .single dialect))
  let batch ← IO.ofExcept (Batching.BatchExecutor.build #[route.seal])
  events.set #[]
  let result ← IO.ofExcept (← batch.execute (outerReq := {}) (state := db)
    (entries := #[.transaction none false #[.transaction none false #[.request none route.operationId]]]))
  let #[.transaction _ true #[.transaction _ true #[.request _ 200 _]]] := result
    | throw (IO.userError "unexpected batch result")
  unless (← events.get) == #["begin", "save", "READ notes", "release", "commit"] do
    throw (IO.userError "batch failed")
  IO.println "External dialect passed"
