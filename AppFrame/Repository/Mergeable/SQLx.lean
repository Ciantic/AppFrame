module

import Std.Data.HashMap
public import AppFrame.Repository.Mergeable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Mergeable

/-- Execute a previously planned `MergePlan α` on a `Db` inside a transaction or savepoint.
Reorders `RETURNING` rows to match the input batch order, diagnoses missing rows on versioned models
as `.versionConflict` vs `.notFound`, and classifies PostgreSQL `23505` (unique violation) as
`.conflict` and `23503` (foreign key violation) as `.foreignKeyViolation`, rolling back cleanly on
any error. -/
public def Db.executeMergePlan {α : Type} (self : Db) (plan : MergePlan α) :
    IO (Except MergeError (Array (MergeOutcome α))) := do
  self.withTxIf fun db => do
    try
      let rows ← db.query plan.rendered.sql plan.rendered.params
      let mut returnedMap : Std.HashMap String (MergeOutcome α) := {}
      for row in rows do
        match plan.decodeRowWithKey row with
        | .error err => return (false, .error (.sqlError err))
        | .ok (k, o) => returnedMap := returnedMap.insert k o
      if returnedMap.size == plan.expectedKeys.size then
        let mut ordered : Array (MergeOutcome α) := Array.mkEmpty plan.expectedKeys.size
        for k in plan.expectedKeys do
          match returnedMap[k]? with
          | some o => ordered := ordered.push o
          | none =>
            return (false, .error (.sqlError s!"merge RETURNING missing expected key {k}"))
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

/-- Merge a batch of `Mergeable.Merge M` records and return `MergeOutcome (Mergeable.Result M)`
(`M.PKV` for versioned models, `M.PK` for unversioned models) in input order. -/
public def Db.merge {M : Type} [Mergeable M] (self : Db)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome (Mergeable.Result M)))) := do
  match planMerge (M := M) merges limits with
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

/-- Merge a batch of `Mergeable.Merge M` records and return `MergeOutcome M` (full `M` rows via
`RETURNING`) in input order. -/
public def Db.mergeReturning {M : Type} [Mergeable M] (self : Db)
    (merges : Array (Mergeable.Merge M)) (limits : MergeLimits := {}) :
    IO (Except MergeError (Array (MergeOutcome M))) := do
  match planMergeReturning (M := M) merges limits with
  | .error err => return .error err
  | .ok plan => self.executeMergePlan plan

/-- Merge a single `Mergeable.Merge M` record and return its `MergeOutcome M` via `RETURNING`. -/
public def Db.mergeOneReturning {M : Type} [Mergeable M] (self : Db)
    (item : Mergeable.Merge M) : IO (Except MergeError (MergeOutcome M)) := do
  match ← self.mergeReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"mergeOneReturning for '{Mergeable.entityName M}' returned no row")

end AppFrame.SQLx
