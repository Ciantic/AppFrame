module

public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
public structure LanguageCode where
  value : String
  deriving DbColumn

namespace LanguageCode

public instance : AppFrame.Validation.Validatable LanguageCode where
  validate lc := (fun v => ⟨v⟩) <$> AppFrame.Validation.pattern "^[a-zA-Z]{2}$"
    "invalid_language_code" "must be a 2-letter ISO 639-1 language code" "" lc.value

public instance : AppFrame.Schema.Schema LanguageCode where
  schema := AppFrame.Schema.SchemaExpr.regex .string "^[a-zA-Z]{2}$"
    |>.branded "LanguageCode" (some "ISO 639-1 language code.")

public def validate (lc : LanguageCode) : AppFrame.Validation.Validate LanguageCode :=
  AppFrame.Validation.validate lc

public def parse (s : String) : AppFrame.Validation.Validate LanguageCode :=
  AppFrame.Validation.validate ({ value := s } : LanguageCode)

end LanguageCode

end AppFrame.Primitives