module

public import AppFrame.State.Core
public import AppFrame.HTTP
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Patchable
public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Deleteable

namespace AppFrame.Repository

open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

/-- Inputs passed to `QueryAuthorizer.authorize` after `?q=` decoding and validation. -/
public structure QueryAuthContext (M : Type) [Queryable M] where
  query : Query M
  graph : QueryGraph
  limits : QueryLimits

/-- State-driven authorization hook for `GET` query routes on model `M`.
Returning `.ok q'` lets the authorizer scope or rewrite the query (for example by appending
filters) before SQL execution; returning `.error resp` short-circuits the request. -/
public class QueryAuthorizer (S : Type) (M : Type) [Queryable M] where
  authorize : S → QueryAuthContext M → IO (Except AppFrame.HTTP.Response (Query M))
  updateMeta : QueryGraph → AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := fun _ m => m

/-- State-driven authorization hook for batch `POST` insert routes on model `M`. -/
public class InsertAuthorizer (S : Type) (M : Type) [Insertable M] where
  authorize : S → Array (Insertable.Insert M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id

/-- State-driven authorization hook for batch `PATCH` update routes on model `M`. -/
public class PatchAuthorizer (S : Type) (M : Type) [Patchable M] where
  authorize : S → Array (Patchable.Patch M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id

/-- State-driven authorization hook for batch `PUT` merge routes on model `M`. -/
public class MergeAuthorizer (S : Type) (M : Type) [Mergeable M] where
  authorize : S → Array (Mergeable.Merge M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id

/-- State-driven authorization hook for batch `DELETE` routes on model `M`. -/
public class DeleteAuthorizer (S : Type) (M : Type) [Deleteable M] where
  authorize : S → Array (Deleteable.Delete M) → IO (Except AppFrame.HTTP.Response Unit)
  updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id

private def rowAuthMiddleware {S R : Type}
    (auth : S → Array R → IO (Except AppFrame.HTTP.Response Unit))
    (updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta) :
    AppFrame.HTTP.Middleware
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array R)) S)
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array R)) S) :=
  AppFrame.HTTP.Middleware.ofFn (fun next w req => do
    match ← auth w.inner w.ctx.val with
    | .ok () => next w req
    | .error resp => return resp)
    |>.withMeta updateMeta

/-- Attach `QueryAuthorizer S M` to a `Query M` route in `afterValidation`. -/
public def withQueryAuthorizer (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [QueryAuthorizer S M]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (limits : QueryLimits := {}) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph M)
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      let ctx : QueryAuthContext M := { query := w.ctx.val, graph := effectiveGraph, limits }
      match ← QueryAuthorizer.authorize w.inner ctx with
      | .ok q' => next { w with ctx := { val := q' } } req
      | .error resp => return resp)
      |>.withMeta (QueryAuthorizer.updateMeta S M effectiveGraph)
  route.withAfterValidation mw

/-- Attach `InsertAuthorizer S M` to an `Insertable` route in `afterValidation`. -/
public def withInsertAuthorizer (M : Type) [Insertable M]
    {S : Type} [InsertAuthorizer S M]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S)) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (InsertAuthorizer.authorize (M := M)) (InsertAuthorizer.updateMeta S M))

/-- Attach `PatchAuthorizer S M` to a `Patchable` route in `afterValidation`. -/
public def withPatchAuthorizer (M : Type) [Patchable M]
    {S : Type} [PatchAuthorizer S M]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S)) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (PatchAuthorizer.authorize (M := M)) (PatchAuthorizer.updateMeta S M))

/-- Attach `MergeAuthorizer S M` to a `Mergeable` route in `afterValidation`. -/
public def withMergeAuthorizer (M : Type) [Mergeable M]
    {S : Type} [MergeAuthorizer S M]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S)) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (MergeAuthorizer.authorize (M := M)) (MergeAuthorizer.updateMeta S M))

/-- Attach `DeleteAuthorizer S M` to a `Deleteable` route in `afterValidation`. -/
public def withDeleteAuthorizer (M : Type) [Deleteable M]
    {S : Type} [DeleteAuthorizer S M]
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S)) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (DeleteAuthorizer.authorize (M := M)) (DeleteAuthorizer.updateMeta S M))

/-- Attach a one-off post-validation query authorizer closure to a `Query M` route (for example `publicQueryRoute`). -/
public def authorizeQuery {M S : Type}
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S))
    (auth : S → Query M → IO (Except AppFrame.HTTP.Response (Query M)))
    (updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let mw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Middleware.ofFn (fun next w req => do
      match ← auth w.inner w.ctx.val with
      | .ok q' => next { w with ctx := { val := q' } } req
      | .error resp => return resp)
      |>.withMeta updateMeta
  route.withAfterValidation mw

/-- Attach a one-off post-validation row authorizer closure to a batch mutation route
(for example `publicInsertRoute`, `publicPatchRoute`, `publicMergeRoute`, or `publicDeleteRoute`). -/
public def authorizeRows {S R : Type}
    (route : AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array R)) S))
    (auth : S → Array R → IO (Except AppFrame.HTTP.Response Unit))
    (updateMeta : AppFrame.HTTP.RouteMeta → AppFrame.HTTP.RouteMeta := id) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array R)) S) :=
  route.withAfterValidation (rowAuthMiddleware auth updateMeta)

end AppFrame.Repository