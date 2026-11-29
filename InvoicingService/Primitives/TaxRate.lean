import Common

namespace InvoicingService

structure TaxRate where
  value : Float
  deriving Repr, BEq, Common.ToJsonTransparent, Common.FromJsonTransparent

end InvoicingService
