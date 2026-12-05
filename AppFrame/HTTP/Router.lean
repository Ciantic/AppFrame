module

public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Route

namespace AppFrame.HTTP

/-- A composable group of sealed routes sharing state type `S`. -/
public structure Router (S : Type) where
  routes : Array (Route S S) := #[]

/-- An empty `Router S`. -/
public def Router.empty {S : Type} : Router S := {}

/-- Register a `Route S SIn` on a `Router S` by sealing it into `Route S S`. -/
public def Router.addRoute {S SIn : Type} (router : Router S) (route : Route S SIn) : Router S :=
  { router with routes := router.routes.push route.seal }

/-- Register an array of sealed `Route S S` values on a `Router S`. -/
public def Router.addRoutes {S : Type} (router : Router S) (routes : Array (Route S S)) : Router S :=
  { router with routes := router.routes ++ routes }

/-- Apply an outer homogeneous `Middleware S S` to all currently registered routes on `router`. -/
public def Router.use {S : Type} (router : Router S) (mw : Middleware S S) : Router S :=
  { router with routes := router.routes.map (·.withMiddleware mw) }

/-- Apply an outer state-transforming `Middleware SOut SIn` to all currently registered routes on `router`. -/
public def Router.withMiddleware {SOut SIn : Type} (router : Router SIn)
    (mw : Middleware SOut SIn) : Router SOut :=
  { routes := router.routes.map (fun r => r.withMiddleware mw |>.seal) }

/-- Mount a child `Router SIn` onto `router` wrapped with a state-transforming `Middleware SOut SIn`. -/
public def Router.scope {SOut SIn : Type} (router : Router SOut)
    (mw : Middleware SOut SIn) (inner : Router SIn) : Router SOut :=
  router.addRoutes (inner.routes.map (fun r => r.withMiddleware mw |>.seal))

/-- Lower all registered routes in `router` into server-ready `Endpoint S` values. -/
public def Router.toEndpoints {S : Type} (router : Router S) : Array (Endpoint S) :=
  router.routes.map (·.toEndpoint)

end AppFrame.HTTP
