module

public import AppFrame.Repository.Queryable
public import AppFrame.Planning
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Sql (PlanError)
open AppFrame.Repository (RowFetcher)
open AppFrame.Repository.Queryable

private def liftPlanExcept {α : Type} : Except PlanError α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err.toString

/-- Execute a previously planned `QueryPlan α` on a `Db`.
Rejects backend mismatches or plans exceeding the handle's bind budget before running SQL. -/
public def Db.executePlan {α : Type} (self : Db) (plan : QueryPlan α) :
    IO (Array α) := do
  if plan.target.backend != self.target.backend then
    throw <| IO.userError (PlanError.targetMismatch plan.target.backend self.target.backend).toString
  if plan.target.bindBudget > self.target.bindBudget then
    throw <| IO.userError (PlanError.bindBudgetExceeded self.target.backend plan.target.bindBudget self.target.bindBudget).toString
  let fetcher : RowFetcher := fun stmt => self.queryStatement stmt
  let parentRows ← self.queryStatement plan.root
  plan.decodeRows fetcher parentRows

/-- Execute a `Query M` and decode full `M` rows. Rejects partial `select` or `include`. -/
public def Db.queryModels {M : Type} [Queryable M] (self : Db)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) := do
  let plan ← liftPlanExcept <| q.planModels (target := self.target) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` (supporting partial `select` and batched split-query `include`s)
and return `Queryable.Projection M` values. -/
public def Db.queryProjections {M : Type} [Queryable M] (self : Db)
    (q : Query M) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) := do
  let plan ← liftPlanExcept <| q.planProjections (target := self.target) (graph := graph) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` and project rows directly into a custom DTO `Dto` (`@[projection_of M]`),
loading any nested relation fields in batched split-queries without `Present` or `Lean.Json` intermediaries. -/
public def Db.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (self : Db) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) := do
  let plan ← liftPlanExcept <| q.planInto Dto (target := self.target) (limits := limits)
  self.executePlan plan

end AppFrame.SQLx
