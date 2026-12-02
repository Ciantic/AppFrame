module

namespace AppFrame.Runner.State

/-- Typeclass for pure extraction of a dependency `α` from application state `S`. -/
public class FromState (S : Type) (α : Type) where
  fromState : S → α

public instance (priority := low) {S : Type} : FromState S S where
  fromState s := s

/-- Typeclass for scoped acquisition of a dependency `α` from application state `S`. -/
public class WithState (S : Type) (α : Type) where
  withState : S → (α → IO β) → IO β

public instance (priority := low) {S α : Type} [FromState S α] : WithState S α where
  withState s k := FromState.fromState s |> k

/-- Typeclass for running an action inside a transaction/savepoint with an updated state `S`. -/
public class WithTxState (S : Type) where
  withTxIf : {α : Type} → S → (S → IO (Bool × α)) → IO α

end AppFrame.Runner.State
