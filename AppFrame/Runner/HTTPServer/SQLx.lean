import AppFrame.Runner.HTTPServer.Core
import AppFrame.Runner.SQLx

namespace HTTPServer

/-- Extract `SQLx.TxNestable` by opening a nested savepoint on an existing outer `SQLx.TxNestable` in state. -/
instance {S : Type} [FromState S SQLx.TxNestable] : FromRequest S SQLx.TxNestable where
  withExtracted state _req k :=
    SQLx.TxNestable.withTx (FromState.fromState state) fun nestedTx => k nestedTx

/-- Extract `SQLx.TxNestable` by opening a top-level transaction on a `SQLx.Pool` in state. -/
instance (priority := 500) {S : Type} [FromState S SQLx.Pool] : FromRequest S SQLx.TxNestable where
  withExtracted state _req k :=
    SQLx.Pool.withTxNestable (FromState.fromState state) fun tx => k tx

end HTTPServer
