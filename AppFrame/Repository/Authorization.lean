module

public import AppFrame.State.Core
public import AppFrame.Api
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Patchable
public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Deleteable

namespace AppFrame.Repository

open AppFrame.Sql (Backend)
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

/-- Inputs passed to `QueryAuthorizer.authorize` after `?q=` decoding and validation. -/
public structure QueryAuthContext (M : Type) where
  query : Query M
  graph : QueryGraph
  limits : QueryLimits

/-- State-driven authorization hook for `GET` query routes on model `M`.
Returning `.ok q'` lets the authorizer scope or rewrite the query (for example by appending
filters) before SQL execution; returning `.error resp` short-circuits the request. -/
public class QueryAuthorizer (S : Type) (M : Type) [QueryableMeta M] where
  authorize : S → QueryAuthContext M → IO (Except AppFrame.Api.Response (Query M))
  updateMeta : QueryGraph → AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := fun _ m => m

/-- State-driven authorization hook for batch `POST` insert routes on model `M` on backend `b`. -/
public class InsertAuthorizer (b : Backend) (S : Type) (M : Type) [Insertable b M] where
  authorize : S → Array (Insertable.Insert b M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id

/-- State-driven authorization hook for batch `PATCH` update routes on model `M` on backend `b`. -/
public class PatchAuthorizer (b : Backend) (S : Type) (M : Type) [Patchable b M] where
  authorize : S → Array (Patchable.Patch b M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id

/-- State-driven authorization hook for batch `PUT` merge routes on model `M` on backend `b`. -/
public class MergeAuthorizer (b : Backend) (S : Type) (M : Type) [Mergeable b M] where
  authorize : S → Array (Mergeable.Merge b M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id

/-- State-driven authorization hook for batch `DELETE` routes on model `M` on backend `b`. -/
public class DeleteAuthorizer (b : Backend) (S : Type) (M : Type) [Deleteable b M] where
  authorize : S → Array (Deleteable.Delete b M) → IO (Except AppFrame.Api.Response Unit)
  updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id

private def rowAuthMiddleware {S R : Type}
    (auth : S → Array R → IO (Except AppFrame.Api.Response Unit))
    (updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta) :
    AppFrame.Api.Middleware
      (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array R)) S)
      (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array R)) S) :=
  AppFrame.Api.Middleware.ofFn (fun next w req => do
    match ← auth w.inner w.ctx.val with
    | .ok () => next w req
    | .error resp => return resp)
    |>.withMeta updateMeta

/-- Attach `QueryAuthorizer S M` to a `Query M` route in `afterValidation`. -/
public def withQueryAuthorizer {b : Backend} (M : Type) [Queryable b M] [OptQueryGraph b M]
    {S : Type} [QueryAuthorizer S M]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (graph? : Option QueryGraph := none)
    (limits : QueryLimits := {}) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let effectiveGraph := graph?.getD (OptQueryGraph.graph b M)
  let mw :
      AppFrame.Api.Middleware
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
    AppFrame.Api.Middleware.ofFn (fun next w req => do
      let ctx : QueryAuthContext M := { query := w.ctx.val, graph := effectiveGraph, limits }
      match ← QueryAuthorizer.authorize w.inner ctx with
      | .ok q' => next { w with ctx := { val := q' } } req
      | .error resp => return resp)
      |>.withMeta (QueryAuthorizer.updateMeta S M effectiveGraph)
  route.withAfterValidation mw

/-- Attach `InsertAuthorizer b S M` to an `Insertable` route in `afterValidation`. -/
public def withInsertAuthorizer {b : Backend} (M : Type) [Insertable b M]
    {S : Type} [InsertAuthorizer b S M]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S)) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (InsertAuthorizer.authorize (b := b) (M := M)) (InsertAuthorizer.updateMeta b S M))

/-- Attach `PatchAuthorizer b S M` to a `Patchable` route in `afterValidation`. -/
public def withPatchAuthorizer {b : Backend} (M : Type) [Patchable b M]
    {S : Type} [PatchAuthorizer b S M]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch b M))) S)) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch b M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (PatchAuthorizer.authorize (b := b) (M := M)) (PatchAuthorizer.updateMeta b S M))

/-- Attach `MergeAuthorizer b S M` to a `Mergeable` route in `afterValidation`. -/
public def withMergeAuthorizer {b : Backend} (M : Type) [Mergeable b M]
    {S : Type} [MergeAuthorizer b S M]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S)) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (MergeAuthorizer.authorize (b := b) (M := M)) (MergeAuthorizer.updateMeta b S M))

/-- Attach `DeleteAuthorizer b S M` to a `Deleteable` route in `afterValidation`. -/
public def withDeleteAuthorizer {b : Backend} (M : Type) [Deleteable b M]
    {S : Type} [DeleteAuthorizer b S M]
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S)) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S) :=
  route.withAfterValidation
    (rowAuthMiddleware (DeleteAuthorizer.authorize (b := b) (M := M)) (DeleteAuthorizer.updateMeta b S M))

/-- Attach a one-off post-validation query authorizer closure to a `Query M` route (for example `publicQueryRoute`). -/
public def authorizeQuery {M S : Type}
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S))
    (auth : S → Query M → IO (Except AppFrame.Api.Response (Query M)))
    (updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
  let mw :
      AppFrame.Api.Middleware
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
    AppFrame.Api.Middleware.ofFn (fun next w req => do
      match ← auth w.inner w.ctx.val with
      | .ok q' => next { w with ctx := { val := q' } } req
      | .error resp => return resp)
      |>.withMeta updateMeta
  route.withAfterValidation mw

/-- Attach a one-off post-validation row authorizer closure to a batch mutation route
(for example `publicInsertRoute`, `publicPatchRoute`, `publicMergeRoute`, or `publicDeleteRoute`). -/
public def authorizeRows {S R : Type}
    (route : AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array R)) S))
    (auth : S → Array R → IO (Except AppFrame.Api.Response Unit))
    (updateMeta : AppFrame.Api.RouteMeta → AppFrame.Api.RouteMeta := id) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array R)) S) :=
  route.withAfterValidation (rowAuthMiddleware auth updateMeta)

end AppFrame.Repository
