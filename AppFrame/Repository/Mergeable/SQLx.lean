module

public import AppFrame.Repository.Mergeable
public import AppFrame.Planning
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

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

/-- Execute a previously planned `MergePlan α` on a `Db` inside a transaction or savepoint. -/
public def Db.executeMergePlan {α : Type} (self : Db) (plan : MergePlan α) :
    IO (Except MergeError (Array (MergeOutcome α))) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapMergeExecError err)

/-- Merge a batch of `Mergeable.Merge M` records and return `MergeOutcome (Mergeable.Result M)`. -/
public def Db.merge {M : Type} [Mergeable M] (self : Db)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome (Mergeable.Result M)))) := do
  match AppFrame.Planning.planMerge (M := M) (target := self.target) merges limits with
  | .error err => return .error err
  | .ok plan => self.executeMergePlan plan

/-- Merge a single `Mergeable.Merge M` record and return its `MergeOutcome (Mergeable.Result M)`. -/
public def Db.mergeOne {M : Type} [Mergeable M] (self : Db)
    (item : Mergeable.Merge M) : IO (Except MergeError (MergeOutcome (Mergeable.Result M))) := do
  match ← self.merge (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"mergeOne for '{Mergeable.entityName M}' returned no result")

/-- Merge a batch of `Mergeable.Merge M` records and return `MergeOutcome M`. -/
public def Db.mergeReturning {M : Type} [Mergeable M] (self : Db)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome M))) := do
  match AppFrame.Planning.planMergeReturning (M := M) (target := self.target) merges limits with
  | .error err => return .error err
  | .ok plan => self.executeMergePlan plan

/-- Merge a single `Mergeable.Merge M` record and return its `MergeOutcome M`. -/
public def Db.mergeOneReturning {M : Type} [Mergeable M] (self : Db)
    (item : Mergeable.Merge M) : IO (Except MergeError (MergeOutcome M)) := do
  match ← self.mergeReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"mergeOneReturning for '{Mergeable.entityName M}' returned no row")

end AppFrame.SQLx
