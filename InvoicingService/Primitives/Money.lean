import Common

namespace InvoicingService

structure Money where
  amount : Float
  deriving Repr, BEq, Common.ToJsonTransparent, Common.FromJsonTransparent

end InvoicingService
