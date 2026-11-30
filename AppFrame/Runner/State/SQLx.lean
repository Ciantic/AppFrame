import AppFrame.Runner.State.Core
import AppFrame.Runner.SQLx

namespace State

/-- Acquire `SQLx.TxNestable` by opening a nested savepoint on an existing outer `SQLx.TxNestable` in state. -/
instance {S : Type} [FromState S SQLx.TxNestable] : WithState S SQLx.TxNestable where
  withState state k :=
    SQLx.TxNestable.withTx (FromState.fromState state) fun nestedTx => k nestedTx

/-- Acquire `SQLx.TxNestable` by opening a top-level transaction on a `SQLx.Pool` in state. -/
instance (priority := 500) {S : Type} [FromState S SQLx.Pool] : WithState S SQLx.TxNestable where
  withState state k :=
    SQLx.Pool.withTxNestable (FromState.fromState state) fun tx => k tx

end State
