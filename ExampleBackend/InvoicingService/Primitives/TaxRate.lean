module

public import AppFrame

open AppFrame

namespace InvoicingService

public structure TaxRate where
  value : Float
  deriving DbColumn

public instance : AppFrame.Validation.Validatable TaxRate where
  validate t :=
    (fun v => ⟨v⟩) <$> AppFrame.Validation.andBoth
      (AppFrame.Validation.finite "invalid_tax_rate" "must be a finite number")
      (AppFrame.Validation.minFloat 0 "invalid_tax_rate" "must be a non-negative number")
      t.value

public instance : AppFrame.Schema.Schema TaxRate where
  schema := AppFrame.Schema.SchemaExpr.min .number 0 |>.branded "TaxRate"

end InvoicingService
