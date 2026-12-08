module

public import Std.Time
public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
@[db_default "now()"]
public structure UpdatedAt where
  value : Std.Time.Timestamp
  deriving DbColumn

public instance : AppFrame.Validation.Validatable UpdatedAt where
  validate := pure

end AppFrame.Primitives