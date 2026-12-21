module

public import AppFrame.Sql.Target

namespace AppFrame.Sql

@[expose, match_pattern] public def Backend.postgres : Backend := ⟨"postgres"⟩

public def Target.postgres : Target := { backend := .postgres, bindBudget := 65535 }

end AppFrame.Sql
