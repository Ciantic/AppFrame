module

public import AppFrame.Repository.Queryable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Queryable

private def liftSqlxExcept {α : Type} : Except String α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err

/-- Execute a previously planned `QueryPlan α` on a `Db`. -/
public def Db.executePlan {α : Type} (self : Db) (plan : QueryPlan α) :
    IO (Array α) := do
  let fetcher : RowFetcher := fun sql params => self.query sql params
  let parentRows ← self.query plan.rendered.sql plan.rendered.params
  plan.decodeRows fetcher parentRows

/-- Execute a `Query M` and decode full `M` rows. Rejects partial `select` or `include`. -/
public def Db.queryModels {M : Type} [Queryable M] (self : Db)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) := do
  let plan ← liftSqlxExcept <| q.planModels (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` (supporting partial `select` and batched split-query `include`s)
and return `Queryable.Projection M` values. -/
public def Db.queryProjections {M : Type} [Queryable M] (self : Db)
    (q : Query M) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) := do
  let plan ← liftSqlxExcept <| q.planProjections (graph := graph) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` and project rows directly into a custom DTO `Dto` (`@[projection_of M]`),
loading any nested relation fields in batched split-queries without `Present` or `Lean.Json` intermediaries. -/
public def Db.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (self : Db) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) := do
  let plan ← liftSqlxExcept <| q.planInto Dto (limits := limits)
  self.executePlan plan

end AppFrame.SQLx
