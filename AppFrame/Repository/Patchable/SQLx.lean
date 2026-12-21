module

public import AppFrame.Repository.Patchable
public import AppFrame.Planning
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Patchable

private def mapPatchExecError : WriteExecError → PatchError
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

/-- Execute a previously planned `PatchPlan α` on a `Db` inside a transaction or savepoint. -/
public def Db.executePatchPlan {α : Type} (self : Db) (plan : PatchPlan α) :
    IO (Except PatchError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapPatchExecError err)

/-- Patch a batch of `Patchable.Patch M` records and return `Patchable.Result M` in input order. -/
public def Db.patch {M : Type} [Patchable M] (self : Db)
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    IO (Except PatchError (Array (Patchable.Result M))) := do
  match AppFrame.Planning.planPatch (M := M) (target := self.target) patches limits with
  | .error err => return .error err
  | .ok plan => self.executePatchPlan plan

/-- Patch a single `Patchable.Patch M` record and return its `Patchable.Result M`. -/
public def Db.patchOne {M : Type} [Patchable M] (self : Db)
    (item : Patchable.Patch M) : IO (Except PatchError (Patchable.Result M)) := do
  match ← self.patch (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"patchOne for '{Patchable.entityName M}' returned no result")

/-- Patch a batch of `Patchable.Patch M` records and return full `M` rows via `RETURNING` in input order. -/
public def Db.patchReturning {M : Type} [Patchable M] (self : Db)
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    IO (Except PatchError (Array M)) := do
  match AppFrame.Planning.planPatchReturning (M := M) (target := self.target) patches limits with
  | .error err => return .error err
  | .ok plan => self.executePatchPlan plan

/-- Patch a single `Patchable.Patch M` record and return the full `M` row via `RETURNING`. -/
public def Db.patchOneReturning {M : Type} [Patchable M] (self : Db)
    (item : Patchable.Patch M) : IO (Except PatchError M) := do
  match ← self.patchReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"patchOneReturning for '{Patchable.entityName M}' returned no row")

end AppFrame.SQLx
