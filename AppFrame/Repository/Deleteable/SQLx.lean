module

import Std.Data.HashMap
public import AppFrame.Repository.Deleteable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Deleteable

/-- Execute a previously planned `DeletePlan α` on a `Db` inside a transaction or savepoint.
Reorders `RETURNING` rows to match the input batch order, diagnoses missing rows on versioned models
as `.versionConflict` vs `.notFound`, and classifies PostgreSQL `23503` (foreign key violation) as
`.foreignKeyViolation`, rolling back cleanly on any error. -/
public def Db.executeDeletePlan {α : Type} (self : Db) (plan : DeletePlan α) :
    IO (Except DeleteError (Array α)) := do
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
            return (false, .error (.sqlError s!"delete RETURNING missing expected key {k}"))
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
      | .foreignKeyViolation => return (false, .error (.foreignKeyViolation msg))
      | _ => throw e

/-- Hard-delete a batch of `Deleteable.Delete M` records and return `Deleteable.Key M` (`M.PK`)
in input order. -/
public def Db.delete {M : Type} [Deleteable M] (self : Db)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array (Deleteable.Key M))) := do
  match planDelete (M := M) items limits with
  | .error err => return .error err
  | .ok plan => self.executeDeletePlan plan

/-- Hard-delete a single `Deleteable.Delete M` record and return its `Deleteable.Key M` (`M.PK`). -/
public def Db.deleteOne {M : Type} [Deleteable M] (self : Db)
    (item : Deleteable.Delete M) : IO (Except DeleteError (Deleteable.Key M)) := do
  match ← self.delete (M := M) #[item] with
  | .error err => return .error err
  | .ok results =>
    match results[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"deleteOne for '{Deleteable.entityName M}' returned no result")

/-- Hard-delete a batch of `Deleteable.Delete M` records and return full `M` rows via `RETURNING`
in input order. -/
public def Db.deleteReturning {M : Type} [Deleteable M] (self : Db)
    (items : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    IO (Except DeleteError (Array M)) := do
  match planDeleteReturning (M := M) items limits with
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
