module

public import AppFrame.Repository.Insertable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Insertable

/-- Execute a previously planned `InsertPlan α` on a `Db` inside a transaction or savepoint.
Classifies PostgreSQL `23505` (unique violation) as `.conflict` and `23503` (foreign key violation)
as `.foreignKeyViolation`, rolling back the transaction/savepoint cleanly on constraint errors. -/
public def Db.executeInsertPlan {α : Type} (self : Db) (plan : InsertPlan α) :
    IO (Except InsertError (Array α)) := do
  self.withTxIf fun db => do
    try
      let rows ← db.query plan.rendered.sql plan.rendered.params
      match plan.decodeRows rows with
      | .ok decoded => return (true, .ok decoded)
      | .error err => return (false, .error (.sqlError err))
    catch e =>
      let msg := toString e
      match classifySqlError msg with
      | .uniqueViolation => return (false, .error (.conflict msg))
      | .foreignKeyViolation => return (false, .error (.foreignKeyViolation msg))
      | _ => throw e

/-- Insert a batch of `Insertable.Insert M` records and return their primary keys. -/
public def Db.insert {M : Type} [Insertable M] (self : Db)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array (Insertable.Key M))) := do
  match planInsert (M := M) inserts limits with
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
  match planInsertReturning (M := M) inserts limits with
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
