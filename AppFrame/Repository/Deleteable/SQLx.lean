module

public import AppFrame.Repository.Deleteable
public import AppFrame.Planning
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Deleteable

private def mapDeleteExecError : WriteExecError → DeleteError
  | .planError pe => .planError pe
  | .defaultGenerationFailed _ _ _ d => .sqlError d
  | .notFound d => .notFound d
  | .versionConflict d => .versionConflict d
  | .decodeError d => .sqlError d
  | .driverError derr =>
    match derr.kind with
    | .foreignKeyViolation => .foreignKeyViolation derr.toString
    | .busy => .busy derr.toString
    | _ => .sqlError derr.toString

/-- Execute a previously planned `DeletePlan α` on a `Db` inside a transaction or savepoint. -/
public def Db.executeDeletePlan {α : Type} (self : Db) (plan : DeletePlan α) :
    IO (Except DeleteError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapDeleteExecError err)

/-- Hard-delete a batch of `Deleteable.Delete M` records and return `Deleteable.Key M` in input order. -/
public def Db.delete {M : Type} [Deleteable M] (self : Db)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array (Deleteable.Key M))) := do
  match AppFrame.Planning.planDelete (M := M) (target := self.target) items limits with
  | .error err => return .error err
  | .ok plan => self.executeDeletePlan plan

/-- Hard-delete a single `Deleteable.Delete M` record and return its `Deleteable.Key M`. -/
public def Db.deleteOne {M : Type} [Deleteable M] (self : Db)
    (item : Deleteable.Delete M) : IO (Except DeleteError (Deleteable.Key M)) := do
  match ← self.delete (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"deleteOne for '{Deleteable.entityName M}' returned no result")

/-- Hard-delete a batch of `Deleteable.Delete M` records and return full `M` rows via `RETURNING`. -/
public def Db.deleteReturning {M : Type} [Deleteable M] (self : Db)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array M)) := do
  match AppFrame.Planning.planDeleteReturning (M := M) (target := self.target) items limits with
  | .error err => return .error err
  | .ok plan => self.executeDeletePlan plan

/-- Hard-delete a single `Deleteable.Delete M` record and return the full `M` row via `RETURNING`. -/
public def Db.deleteOneReturning {M : Type} [Deleteable M] (self : Db)
    (item : Deleteable.Delete M) : IO (Except DeleteError M) := do
  match ← self.deleteReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"deleteOneReturning for '{Deleteable.entityName M}' returned no row")

end AppFrame.SQLx
