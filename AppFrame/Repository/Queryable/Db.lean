module

public import AppFrame.Repository.Queryable
public import AppFrame.Planning
public import AppFrame.Db

namespace AppFrame

open AppFrame.Sql (PlanError)
open AppFrame.Repository (RowFetcher)
open AppFrame.Repository.Queryable

private def liftPlanExcept {α : Type} : Except PlanError α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err.toString

/-- Execute a previously planned `QueryPlan α` on a `Db b`.
Rejects backend mismatches or plans exceeding the handle's bind budget before running SQL. -/
public def Db.executePlan {b : AppFrame.Sql.Backend} {α : Type} (self : Db b) (plan : QueryPlan α) :
    IO (Array α) := do
  if plan.target.backend != self.target.backend then
    throw <| IO.userError (PlanError.targetMismatch plan.target.backend self.target.backend).toString
  if plan.target.bindBudget > self.target.bindBudget then
    throw <| IO.userError (PlanError.bindBudgetExceeded self.target.backend plan.target.bindBudget self.target.bindBudget).toString
  let fetcher : RowFetcher := fun stmt => self.queryStatement stmt
  let parentRows ← self.queryStatement plan.root
  plan.decodeRows fetcher parentRows

/-- Execute a `Query M` and decode full `M` rows. Rejects partial `select` or `include`. -/
public def Db.queryModels {b : AppFrame.Sql.Backend} {M : Type} [Queryable b M] (self : Db b)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) := do
  let plan ← liftPlanExcept <| q.planModels (target := self.target) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` (supporting partial `select` and batched split-query `include`s)
and return `QueryableMeta.Projection M` values. -/
public def Db.queryProjections {b : AppFrame.Sql.Backend} {M : Type} [Queryable b M] (self : Db b)
    (q : Query M) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    IO (Array (QueryableMeta.Projection M)) := do
  let plan ← liftPlanExcept <| q.planProjections (target := self.target) (graph := graph) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` and project rows directly into a custom DTO `Dto` (`@[projection_of M]`),
loading any nested relation fields in batched split-queries without `Present` or `Lean.Json` intermediaries. -/
public def Db.queryInto {b : AppFrame.Sql.Backend} {M : Type} (Dto : Type) [Queryable b M] [QueryProjection b M Dto]
    (self : Db b) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) := do
  let plan ← liftPlanExcept <| q.planInto Dto (target := self.target) (limits := limits)
  self.executePlan plan

end AppFrame
