module

public import AppFrame.Repository.Queryable
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Repository.Queryable

private def liftSqlxExcept {α : Type} : Except String α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err

/-- Execute a previously planned `QueryPlan α` on a `TxNestable`. -/
public def TxNestable.executePlan {α : Type} (self : TxNestable) (plan : QueryPlan α) :
    IO (Array α) := do
  let fetcher : RowFetcher := fun sql params => self.query sql params
  let parentRows ← self.query plan.rendered.sql plan.rendered.params
  plan.decodeRows fetcher parentRows

/-- Execute a previously planned `QueryPlan α` on a `Pool`. -/
public def Pool.executePlan {α : Type} (pool : Pool) (plan : QueryPlan α) : IO (Array α) :=
  (TxNestable.fromPool pool).executePlan plan

/-- Execute a `Query M` and decode full `M` rows. Rejects partial `select` or `include`. -/
public def TxNestable.queryModels {M : Type} [Queryable M] (self : TxNestable)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) := do
  let plan ← liftSqlxExcept <| q.planModels (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` on a `Pool` and decode full `M` rows. -/
public def Pool.queryModels {M : Type} [Queryable M] (pool : Pool)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) :=
  (TxNestable.fromPool pool).queryModels q limits

/-- Execute a `Query M` (supporting partial `select` and batched split-query `include`s)
and return `Queryable.Projection M` values. -/
public def TxNestable.queryProjections {M : Type} [Queryable M] (self : TxNestable)
    (q : Query M) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) := do
  let plan ← liftSqlxExcept <| q.planProjections (graph := graph) (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` on a `Pool` and return `Queryable.Projection M` values. -/
public def Pool.queryProjections {M : Type} [Queryable M] (pool : Pool)
    (q : Query M) (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) :=
  (TxNestable.fromPool pool).queryProjections q graph limits

/-- Execute a `Query M` and project rows directly into a custom DTO `Dto` (`@[projection_of M]`),
loading any nested relation fields in batched split-queries without `Present` or `Lean.Json` intermediaries. -/
public def TxNestable.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (self : TxNestable) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) := do
  let plan ← liftSqlxExcept <| q.planInto Dto (limits := limits)
  self.executePlan plan

/-- Execute a `Query M` on a `Pool` and project rows directly into a custom DTO `Dto`. -/
public def Pool.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (pool : Pool) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) :=
  (TxNestable.fromPool pool).queryInto Dto q limits

end AppFrame.SQLx
