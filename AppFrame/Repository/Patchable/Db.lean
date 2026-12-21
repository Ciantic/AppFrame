module

public import AppFrame.Repository.Patchable
public import AppFrame.Planning
public import AppFrame.Db

namespace AppFrame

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

/-- Execute a previously planned `PatchPlan α` on a `Db b` inside a transaction or savepoint. -/
public def Db.executePatchPlan {b : AppFrame.Sql.Backend} {α : Type} (self : Db b) (plan : PatchPlan α) :
    IO (Except PatchError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapPatchExecError err)

/-- Patch a batch of `Patchable.Patch b M` records and return `Patchable.Result b M` in input order. -/
public def Db.patch {b : AppFrame.Sql.Backend} {M : Type} [Patchable b M] (self : Db b)
    (patches : Array (Patchable.Patch b M)) (limits : PatchLimits := {}) :
    IO (Except PatchError (Array (Patchable.Result b M))) := do
  match AppFrame.Planning.planPatch (b := b) (M := M) (target := self.target) patches limits with
  | .error err => return .error err
  | .ok plan => self.executePatchPlan plan

/-- Patch a single `Patchable.Patch b M` record and return its `Patchable.Result b M`. -/
public def Db.patchOne {b : AppFrame.Sql.Backend} {M : Type} [Patchable b M] (self : Db b)
    (item : Patchable.Patch b M) : IO (Except PatchError (Patchable.Result b M)) := do
  match ← self.patch (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"patchOne for '{Patchable.entityName b M}' returned no result")

/-- Patch a batch of `Patchable.Patch b M` records and return full `M` rows via `RETURNING` in input order. -/
public def Db.patchReturning {b : AppFrame.Sql.Backend} {M : Type} [Patchable b M] (self : Db b)
    (patches : Array (Patchable.Patch b M)) (limits : PatchLimits := {}) :
    IO (Except PatchError (Array M)) := do
  match AppFrame.Planning.planPatchReturning (b := b) (M := M) (target := self.target) patches limits with
  | .error err => return .error err
  | .ok plan => self.executePatchPlan plan

/-- Patch a single `Patchable.Patch b M` record and return the full `M` row via `RETURNING`. -/
public def Db.patchOneReturning {b : AppFrame.Sql.Backend} {M : Type} [Patchable b M] (self : Db b)
    (item : Patchable.Patch b M) : IO (Except PatchError M) := do
  match ← self.patchReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"patchOneReturning for '{Patchable.entityName b M}' returned no row")

end AppFrame
