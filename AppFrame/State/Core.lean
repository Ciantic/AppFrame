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

/-- Typeclass for pure replacement of a dependency `D` inside application state `S`. -/
public class SetState (S : Type) (D : Type) where
  setState : S → D → S

public instance (priority := low) {S : Type} : SetState S S where
  setState _ s := s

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

public instance (priority := high) {E S : Type} : SetState (WithCtx E S) E where
  setState w e := { w with ctx := e }

public instance (priority := low) {E S D : Type} [SetState S D] : SetState (WithCtx E S) D where
  setState w d := { w with inner := SetState.setState w.inner d }

public instance (priority := 5) {E S D : Type} [WithState S D] : WithState (WithCtx E S) D where
  withState w k := WithState.withState w.inner k

end AppFrame.State
