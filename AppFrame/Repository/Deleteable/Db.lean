module

public import AppFrame.Repository.Deleteable
public import AppFrame.Planning
public import AppFrame.Db

namespace AppFrame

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

/-- Execute a previously planned `DeletePlan α` on a `Db b` inside a transaction or savepoint. -/
public def Db.executeDeletePlan {b : AppFrame.Sql.Backend} {α : Type} (self : Db b) (plan : DeletePlan α) :
    IO (Except DeleteError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapDeleteExecError err)

/-- Hard-delete a batch of `Deleteable.Delete b M` records and return `Deleteable.Key b M` in input order. -/
public def Db.delete {b : AppFrame.Sql.Backend} {M : Type} [Deleteable b M] (self : Db b)
    (items : Array (Deleteable.Delete b M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array (Deleteable.Key b M))) := do
  match AppFrame.Planning.planDelete (b := b) (M := M) (target := self.target) items limits with
  | .error err => return .error err
  | .ok plan => self.executeDeletePlan plan

/-- Hard-delete a single `Deleteable.Delete b M` record and return its `Deleteable.Key b M`. -/
public def Db.deleteOne {b : AppFrame.Sql.Backend} {M : Type} [Deleteable b M] (self : Db b)
    (item : Deleteable.Delete b M) : IO (Except DeleteError (Deleteable.Key b M)) := do
  match ← self.delete (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"deleteOne for '{Deleteable.entityName b M}' returned no result")

/-- Hard-delete a batch of `Deleteable.Delete b M` records and return full `M` rows via `RETURNING`. -/
public def Db.deleteReturning {b : AppFrame.Sql.Backend} {M : Type} [Deleteable b M] (self : Db b)
    (items : Array (Deleteable.Delete b M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array M)) := do
  match AppFrame.Planning.planDeleteReturning (b := b) (M := M) (target := self.target) items limits with
  | .error err => return .error err
  | .ok plan => self.executeDeletePlan plan

/-- Hard-delete a single `Deleteable.Delete b M` record and return the full `M` row via `RETURNING`. -/
public def Db.deleteOneReturning {b : AppFrame.Sql.Backend} {M : Type} [Deleteable b M] (self : Db b)
    (item : Deleteable.Delete b M) : IO (Except DeleteError M) := do
  match ← self.deleteReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"deleteOneReturning for '{Deleteable.entityName b M}' returned no row")

end AppFrame
