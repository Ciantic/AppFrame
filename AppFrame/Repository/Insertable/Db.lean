module

public import AppFrame.Repository.Insertable
public import AppFrame.Planning
public import AppFrame.Db

namespace AppFrame

open AppFrame.Repository.Insertable

private def mapInsertExecError : WriteExecError → InsertError
  | .planError pe => .planError pe
  | .defaultGenerationFailed m f r d => .defaultGenerationFailed m f r d
  | .notFound d => .sqlError s!"unexpected missing row during insert: {d}"
  | .versionConflict d => .conflict d
  | .decodeError d => .sqlError d
  | .driverError derr =>
    match derr.kind with
    | .uniqueViolation => .conflict derr.toString
    | .foreignKeyViolation => .foreignKeyViolation derr.toString
    | .busy => .busy derr.toString
    | _ => .sqlError derr.toString

/-- Execute a previously planned `InsertPlan α` on a `Db b` inside a transaction or savepoint. -/
public def Db.executeInsertPlan {b : AppFrame.Sql.Backend} {α : Type} (self : Db b) (plan : InsertPlan α) :
    IO (Except InsertError (Array α)) := do
  match ← self.executeWritePlan plan.plan with
  | .ok rows => return .ok rows
  | .error err => return .error (mapInsertExecError err)

/-- Insert a batch of `Insertable.Insert b M` records and return their primary keys. -/
public def Db.insert {b : AppFrame.Sql.Backend} {M : Type} [Insertable b M] (self : Db b)
    (inserts : Array (Insertable.Insert b M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array (Insertable.Key b M))) := do
  match AppFrame.Planning.planInsert (b := b) (M := M) (target := self.target) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a single `Insertable.Insert b M` record and return its primary key. -/
public def Db.insertOne {b : AppFrame.Sql.Backend} {M : Type} [Insertable b M] (self : Db b)
    (item : Insertable.Insert b M) : IO (Except InsertError (Insertable.Key b M)) := do
  match ← self.insert (M := M) #[item] with
  | .error err => return .error err
  | .ok keys =>
    match keys[0]? with
    | some k => return .ok k
    | none => return .error (.sqlError s!"insertOne for '{Insertable.entityName b M}' returned no key")

/-- Insert a batch of `Insertable.Insert b M` records and return the full `M` rows via `RETURNING`. -/
public def Db.insertReturning {b : AppFrame.Sql.Backend} {M : Type} [Insertable b M] (self : Db b)
    (inserts : Array (Insertable.Insert b M)) (limits : InsertLimits := {}) :
    IO (Except InsertError (Array M)) := do
  match AppFrame.Planning.planInsertReturning (b := b) (M := M) (target := self.target) inserts limits with
  | .error err => return .error err
  | .ok plan => self.executeInsertPlan plan

/-- Insert a single `Insertable.Insert b M` record and return the full `M` row via `RETURNING`. -/
public def Db.insertOneReturning {b : AppFrame.Sql.Backend} {M : Type} [Insertable b M] (self : Db b)
    (item : Insertable.Insert b M) : IO (Except InsertError M) := do
  match ← self.insertReturning (M := M) #[item] with
  | .error err => return .error err
  | .ok rows =>
    match rows[0]? with
    | some r => return .ok r
    | none => return .error (.sqlError s!"insertOneReturning for '{Insertable.entityName b M}' returned no row")

end AppFrame
