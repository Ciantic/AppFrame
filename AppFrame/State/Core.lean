module

namespace AppFrame.State

/-- Typeclass for pure extraction of a dependency `D` from application state `S`. -/
public class FromState (S : Type) (D : Type) where
  fromState : S → D

public instance (priority := low) {S : Type} : FromState S S where
  fromState s := s

/-- Typeclass for scoped acquisition of a dependency `D` from application state `S`. -/
public class WithState (S : Type) (D : Type) where
  withState : S → (D → IO β) → IO β

public instance (priority := low) {S D : Type} [FromState S D] : WithState S D where
  withState s k := FromState.fromState s |> k

/-- Typeclass for running an action inside a transaction/savepoint with an updated state `S`. -/
public class WithTxState (S : Type) where
  /-- Run an action returning `(commit, result)` of type `Bool × α`; commits when `commit` is `true`
  and rolls back when `false`, returning the `α` result. -/
  withTxIf : {α : Type} → S → (S → IO (Bool × α)) → IO α

/-- Extend an application state `S` with a per-request context value of type `E`.
Middlewares can wrap `S` into `WithCtx E S` so downstream middlewares, guards, and
handlers can require `[FromState S E]` at compile time without recomputing `E`. -/
public structure WithCtx (E : Type) (S : Type) where
  ctx : E
  inner : S

public instance (priority := high) {E S : Type} : FromState (WithCtx E S) E where
  fromState w := w.ctx

public instance (priority := low) {E S D : Type} [FromState S D] : FromState (WithCtx E S) D where
  fromState w := FromState.fromState w.inner

public instance (priority := 5) {E S D : Type} [WithState S D] : WithState (WithCtx E S) D where
  withState w k := WithState.withState w.inner k

public instance {E S : Type} [WithTxState S] : WithTxState (WithCtx E S) where
  withTxIf w f := WithTxState.withTxIf w.inner fun inner' => f { w with inner := inner' }

end AppFrame.State
