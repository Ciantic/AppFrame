module

public import AppFrame

open AppFrame

namespace InvoicingService

/-- Monetary amount in integer minor units (e.g. cents), serialized as a decimal string on the wire and `bigint` in JS. -/
public structure Money where
  amount : Int64
  deriving DbColumn

public instance : Lean.ToJson Money where
  toJson m := AppFrame.Json.int64AsStringToJson m.amount

public instance : Lean.FromJson Money where
  fromJson? j := Money.mk <$> AppFrame.Json.int64AsStringFromJson? j

public instance : AppFrame.Validation.Validatable Money where
  validate := pure

public instance : AppFrame.Schema.Schema Money where
  schema := AppFrame.Schema.SchemaExpr.int64AsString |>.branded "Money"

end InvoicingService
