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

end AppFrame.State
