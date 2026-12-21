module

import AppFrame
import AppFrame.Planning
import AppFrame.Sqlite
import AppFrame.SQLx
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import AppFrame.Repository.Queryable.Db

open AppFrame
open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Queryable

private structure TaskId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

@[db_order (title, createdAt),
  db_query_ops {
    id : (eq, any),
    title : (eq, startsWith, contains),
    done : (eq)
  }]
private structure TaskItem where
  id : TaskId
  title : String
  done : Bool := false
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, BEq, Repr

public def main : IO Unit := do
  let url := (← IO.getEnv "SQLITE_URL").getD "sqlite::memory:"
  IO.println s!"Opening SQLite database: {url}"

  SQLx.withPool url (target := .sqlite) (config := { createIfMissing := true }) fun db => do
    -- 1. Emit and apply SQLite STRICT DDL from the backend-agnostic model schema.
    let stmts ← IO.ofExcept <|
      (Planning.emitSchemaStatements db.target [Sql.Table.schema (b := .sqlite) TaskItem]).mapError (IO.userError ∘ toString)
    for stmt in stmts do
      discard <| db.execute stmt
    IO.println "Schema created."

    -- 2. Insert a batch with application-generated UUIDv7 keys and shared transaction timestamps.
    let inserted ← match ← db.insertReturning (b := .sqlite) (M := TaskItem) #[
        { title := "Write SQLite backend", tags := ["core", "sqlite"] },
        { title := "Verify rollback", tags := ["tests"] }
      ] with
      | .ok rows => pure rows
      | .error err => throw <| IO.userError s!"Insert failed: {err}"
    for t in inserted do
      IO.println s!"Inserted task {t.id.value.value}: \"{t.title}\" (version={t.version.value}, tags={t.tags})"

    -- 3. Demonstrate an atomic batch rollback: patch row 0 with valid version 0,
    --    and row 1 with a stale version 99 -> entire batch rolls back.
    let #[t0, t1] := inserted
      | throw <| IO.userError s!"Expected 2 inserted tasks, got {inserted.size}"
    match ← db.patch (b := .sqlite) (M := TaskItem) #[
        { t0.emptyPatch with done := .present true },
        { id := t1.id, version := { value := 99 }, done := .present true }
      ] with
    | .error (.versionConflict _) =>
      IO.println "Batch patch rejected with versionConflict; rolling back entire batch."
    | .error err => throw <| IO.userError s!"Unexpected patch error: {err}"
    | .ok _ => throw <| IO.userError "Expected versionConflict"

    -- 4. Query back the table to confirm neither row was modified.
    let allTasks ← db.queryModels (TaskItem.query |>.orderBy [TaskItem.cols.title.asc])
    for t in allTasks do
      IO.println s!"After rollback: \"{t.title}\" done={t.done} version={t.version.value}"
