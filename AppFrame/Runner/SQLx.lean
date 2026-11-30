namespace SQLx

@[extern "sqlx_pg_init"]
private opaque initRaw (databaseUrl : @& String) : IO Unit

@[extern "sqlx_pg_query"]
private opaque queryRaw (sql : @& String) (params : @& Array String) : IO String

/-- Initialize the internal PostgreSQL connection pool. -/
def init (databaseUrl : String) : IO Unit :=
  initRaw databaseUrl

/-- Execute a parameterized PostgreSQL query and return rows as a JSON array string. -/
def query (sql : String) (params : Array String := #[]) : IO String :=
  queryRaw sql params

end SQLx
