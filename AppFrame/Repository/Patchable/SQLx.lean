module

import Std.Data.HashMap
public import AppFrame.Repository.Patchable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Patchable

/-- Execute a previously planned `PatchPlan α` on a `Db` inside a transaction or savepoint.
Reorders `RETURNING` rows to match the input batch order, diagnoses missing rows on versioned models
as `.versionConflict` vs `.notFound`, and classifies PostgreSQL `23505` (unique violation) as
`.conflict` and `23503` (foreign key violation) as `.foreignKeyViolation`, rolling back cleanly on
any error. -/
public def Db.executePatchPlan {α : Type} (self : Db) (plan : PatchPlan α) :
    IO (Except PatchError (Array α)) := do
  self.withTxIf fun db => do
    try
      let rows ← db.query plan.rendered.sql plan.rendered.params
      let mut returnedMap : Std.HashMap String α := {}
      for row in rows do
        match plan.decodeRowWithKey row with
        | .error err => return (false, .error (.sqlError err))
        | .ok (k, v) => returnedMap := returnedMap.insert k v
      if returnedMap.size == plan.expectedKeys.size then
        let mut ordered : Array α := Array.mkEmpty plan.expectedKeys.size
        for k in plan.expectedKeys do
          match returnedMap[k]? with
          | some v => ordered := ordered.push v
          | none =>
            return (false, .error (.sqlError s!"patch RETURNING missing expected key {k}"))
        return (true, .ok ordered)
      else
        let missingKeys := plan.expectedKeys.filter (fun k => !returnedMap.contains k)
        let missingDetail := ", ".intercalate missingKeys.toList
        match plan.diagnoseMissing? missingKeys with
        | some diagSql =>
          let existing ← db.query diagSql.sql diagSql.params
          if !existing.isEmpty then
            return (false, .error (.versionConflict missingDetail))
          else
            return (false, .error (.notFound missingDetail))
        | none =>
          return (false, .error (.notFound missingDetail))
    catch e =>
      let msg := toString e
      match classifySqlError msg with
      | .uniqueViolation => return (false, .error (.conflict msg))
      | .foreignKeyViolation => return (false, .error (.foreignKeyViolation msg))
      | _ => throw e

/-- Patch a batch of `Patchable.Patch M` records and return `Patchable.Result M`
(`M.PKV` for versioned models, `M.PK` for unversioned models) in input order. -/
public def Db.patch {M : Type} [Patchable M] (self : Db)
    (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    IO (Except PatchError (Array (Patchable.Result M))) := do
  match planPatch (M := M) patches limits with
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
  match planPatchReturning (M := M) patches limits with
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
