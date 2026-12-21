module

public import AppFrame.Repository.Mergeable
public import AppFrame.Planning
public import AppFrame.Db

namespace AppFrame

open AppFrame.Repository.Mergeable

private def mapMergeExecError : WriteExecError → MergeError
  | .planError pe => .planError pe
  | .defaultGenerationFailed m f r d => .defaultGenerationFailed m f r d
  | .notFound d => .notFound d
  | .versionConflict d => .versionConflict d
  | .decodeError d => .sqlError d
  | .driverError derr =>
    match derr.kind with
    | .uniqueViolation => .conflict derr.toString
    | .foreignKeyViolation => .foreignKeyViolation derr.toString
    | .busy => .busy derr.toString
    | _ => .sqlError derr.toString

/-- Execute a previously planned `MergePlan α` on a `Db b` inside a transaction or savepoint. -/
public def Db.executeMergePlan {b : AppFrame.Sql.Backend} {α : Type} (self : Db b) (plan : MergePlan α) :
    IO (Except MergeError (Array (MergeOutcome α))) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapMergeExecError err)

/-- Merge a batch of `Mergeable.Merge b M` records and return `MergeOutcome (Mergeable.Result b M)`. -/
public def Db.merge {b : AppFrame.Sql.Backend} {M : Type} [Mergeable b M] (self : Db b)
    (merges : Array (Mergeable.Merge b M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome (Mergeable.Result b M)))) := do
  match AppFrame.Planning.planMerge (b := b) (M := M) (target := self.target) merges limits with
  | .error err => return .error err
  | .ok plan => self.executeMergePlan plan

/-- Merge a single `Mergeable.Merge b M` record and return its `MergeOutcome (Mergeable.Result b M)`. -/
public def Db.mergeOne {b : AppFrame.Sql.Backend} {M : Type} [Mergeable b M] (self : Db b)
    (item : Mergeable.Merge b M) : IO (Except MergeError (MergeOutcome (Mergeable.Result b M))) := do
  match ← self.merge (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"mergeOne for '{Mergeable.entityName b M}' returned no result")

/-- Merge a batch of `Mergeable.Merge b M` records and return `MergeOutcome M`. -/
public def Db.mergeReturning {b : AppFrame.Sql.Backend} {M : Type} [Mergeable b M] (self : Db b)
    (merges : Array (Mergeable.Merge b M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome M))) := do
  match AppFrame.Planning.planMergeReturning (b := b) (M := M) (target := self.target) merges limits with
  | .error err => return .error err
  | .ok plan => self.executeMergePlan plan

/-- Merge a single `Mergeable.Merge b M` record and return its `MergeOutcome M`. -/
public def Db.mergeOneReturning {b : AppFrame.Sql.Backend} {M : Type} [Mergeable b M] (self : Db b)
    (item : Mergeable.Merge b M) : IO (Except MergeError (MergeOutcome M)) := do
  match ← self.mergeReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"mergeOneReturning for '{Mergeable.entityName b M}' returned no row")

end AppFrame
