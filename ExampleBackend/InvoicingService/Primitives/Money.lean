module

public import AppFrame.Common

open AppFrame

namespace InvoicingService

public structure Money where
  amount : Float
  deriving Common.Primitive

end InvoicingService
