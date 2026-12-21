module

public import AppFrame.Repository.Insertable
public import AppFrame.Planning
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Insertable

private def mapInsertExecError : WriteExecError → InsertError
  | .planError pe => .planError pe
  | .defaultGenerationFailed m f r d => .defaultGenerationFailed m f r d
  | .notFound d => .sqlError s!"unexpected missing row during insert: {d}"
  | .versionConflict d => .conflict d
  | .decodeError d => .sqlError d
  | .driverError derr =>
    match derr.kind with
    | .uniqueViolation => .conflict derr.toString
    | .foreignKeyViolation => .foreignKeyViolation derr.toString
    | .busy => .busy derr.toString
    | _ => .sqlError derr.toString

/-- Execute a previously planned `InsertPlan α` on a `Db` inside a transaction or savepoint. -/
public def Db.executeInsertPlan {α : Type} (self : Db) (plan : InsertPlan α) :
    IO (Except InsertError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapInsertExecError err)

/-- Insert a batch of `Insertable.Insert M` records and return their primary keys. -/
public def Db.insert {M : Type} [Insertable M] (self : Db)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array (Insertable.Key M))) := do
  match AppFrame.Planning.planInsert (M := M) (target := self.target) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a single `Insertable.Insert M` record and return its primary key. -/
public def Db.insertOne {M : Type} [Insertable M] (self : Db)
    (item : Insertable.Insert M) : IO (Except InsertError (Insertable.Key M)) := do
  match ← self.insert (M := M) #[item] with
  | .error err => return .error err
  | .ok keys =>
    match keys[0]? with
    | some k => return .ok k
    | none => return .error (.sqlError s!"insertOne for '{Insertable.entityName M}' returned no key")

/-- Insert a batch of `Insertable.Insert M` records and return the full `M` rows via `RETURNING`. -/
public def Db.insertReturning {M : Type} [Insertable M] (self : Db)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array M)) := do
  match AppFrame.Planning.planInsertReturning (M := M) (target := self.target) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a single `Insertable.Insert M` record and return the full `M` row via `RETURNING`. -/
public def Db.insertOneReturning {M : Type} [Insertable M] (self : Db)
    (item : Insertable.Insert M) : IO (Except InsertError M) := do
  match ← self.insertReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"insertOneReturning for '{Insertable.entityName M}' returned no row")

end AppFrame.SQLx
