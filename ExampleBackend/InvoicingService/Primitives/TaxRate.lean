module

public import AppFrame.Common

open AppFrame

namespace InvoicingService

public structure TaxRate where
  value : Float
  deriving Common.Primitive

end InvoicingService
