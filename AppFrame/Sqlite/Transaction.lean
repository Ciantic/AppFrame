module

namespace AppFrame.Sqlite.Transaction

public def beginImmediateSql : String :=
  "BEGIN IMMEDIATE"

public def savepointSql (name : String) : String :=
  s!"SAVEPOINT {name}"

public def releaseSavepointSql (name : String) : String :=
  s!"RELEASE SAVEPOINT {name}"

public def rollbackToSavepointSql (name : String) : String :=
  s!"ROLLBACK TO SAVEPOINT {name}"

end AppFrame.Sqlite.Transaction
