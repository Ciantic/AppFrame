module

public import AppFrame.Repository.Insertable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Insertable

/-- Execute a previously planned `InsertPlan α` on a `TxNestable` inside a transaction or savepoint.
Classifies PostgreSQL `23505` (unique violation) as `.conflict` and `23503` (foreign key violation)
as `.foreignKeyViolation`, rolling back the transaction/savepoint cleanly on constraint errors. -/
public def TxNestable.executeInsertPlan {α : Type} (self : TxNestable) (plan : InsertPlan α) :
    IO (Except InsertError (Array α)) := do
  self.withTxIf fun tx => do
    try
      let rows ← tx.query plan.rendered.sql plan.rendered.params
      match plan.decodeRows rows with
      | .ok decoded => return (true, .ok decoded)
      | .error err => return (false, .error (.sqlError err))
    catch e =>
      let msg := toString e
      match classifySqlError msg with
      | .uniqueViolation => return (false, .error (.conflict msg))
      | .foreignKeyViolation => return (false, .error (.foreignKeyViolation msg))
      | _ => throw e

/-- Execute a previously planned `InsertPlan α` on a `Pool`. -/
public def Pool.executeInsertPlan {α : Type} (pool : Pool) (plan : InsertPlan α) :
    IO (Except InsertError (Array α)) :=
  (TxNestable.fromPool pool).executeInsertPlan plan

/-- Insert a batch of `Insertable.Insert M` records and return their primary keys. -/
public def TxNestable.insert {M : Type} [Insertable M] (self : TxNestable)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array (Insertable.Key M))) := do
  match planInsert (M := M) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a batch of `Insertable.Insert M` records on a `Pool` and return their primary keys. -/
public def Pool.insert {M : Type} [Insertable M] (pool : Pool)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array (Insertable.Key M))) :=
  (TxNestable.fromPool pool).insert inserts limits

/-- Insert a single `Insertable.Insert M` record and return its primary key. -/
public def TxNestable.insertOne {M : Type} [Insertable M] (self : TxNestable)
    (item : Insertable.Insert M) : IO (Except InsertError (Insertable.Key M)) := do
  match ← self.insert (M := M) #[item] with
  | .error err => return .error err
  | .ok keys =>
    match keys[0]? with
    | some k => return .ok k
    | none => return .error (.sqlError s!"insertOne for '{Insertable.entityName M}' returned no key")

/-- Insert a single `Insertable.Insert M` record on a `Pool` and return its primary key. -/
public def Pool.insertOne {M : Type} [Insertable M] (pool : Pool)
    (item : Insertable.Insert M) : IO (Except InsertError (Insertable.Key M)) :=
  (TxNestable.fromPool pool).insertOne item

/-- Insert a batch of `Insertable.Insert M` records and return the full `M` rows via `RETURNING`. -/
public def TxNestable.insertReturning {M : Type} [Insertable M] (self : TxNestable)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array M)) := do
  match planInsertReturning (M := M) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a batch of `Insertable.Insert M` records on a `Pool` and return the full `M` rows. -/
public def Pool.insertReturning {M : Type} [Insertable M] (pool : Pool)
    (inserts : Array (Insertable.Insert M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array M)) :=
  (TxNestable.fromPool pool).insertReturning inserts limits

/-- Insert a single `Insertable.Insert M` record and return the full `M` row via `RETURNING`. -/
public def TxNestable.insertOneReturning {M : Type} [Insertable M] (self : TxNestable)
    (item : Insertable.Insert M) : IO (Except InsertError M) := do
  match ← self.insertReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"insertOneReturning for '{Insertable.entityName M}' returned no row")

/-- Insert a single `Insertable.Insert M` record on a `Pool` and return the full `M` row. -/
public def Pool.insertOneReturning {M : Type} [Insertable M] (pool : Pool)
    (item : Insertable.Insert M) : IO (Except InsertError M) :=
  (TxNestable.fromPool pool).insertOneReturning item

end AppFrame.SQLx
