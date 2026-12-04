module

public import Std.Time
public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
public structure DeletedAt where
  value : Option Std.Time.Timestamp := none
  deriving DbColumn

public instance : AppFrame.Validation.Validatable DeletedAt where
  validate := pure

end AppFrame.Primitives