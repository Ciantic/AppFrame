module

public import Std.Time
public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
@[db_default "now()"]
public structure CreatedAt where
  value : Std.Time.Timestamp
  deriving DbColumn

public instance : AppFrame.Validation.Validatable CreatedAt where
  validate := pure

end AppFrame.Primitives