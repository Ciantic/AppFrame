module

public import AppFrame.Sql.Target

namespace AppFrame.Sql

@[expose, match_pattern] public def Backend.sqlite : Backend := ⟨"sqlite"⟩

public def Target.sqlite : Target := { backend := .sqlite, bindBudget := 999 }

end AppFrame.Sql
