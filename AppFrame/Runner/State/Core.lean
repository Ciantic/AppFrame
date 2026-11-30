namespace State

/-- Typeclass for pure extraction of a dependency `α` from application state `S`. -/
class FromState (S : Type) (α : Type) where
  fromState : S → α

instance (priority := low) {S : Type} : FromState S S where
  fromState s := s

/-- Typeclass for scoped acquisition of a dependency `α` from application state `S`. -/
class WithState (S : Type) (α : Type) where
  withState : S → (α → IO β) → IO β

instance (priority := low) {S α : Type} [FromState S α] : WithState S α where
  withState s k := k (FromState.fromState s)

end State
