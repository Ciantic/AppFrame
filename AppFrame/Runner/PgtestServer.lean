module

namespace AppFrame.Runner.PgtestServer

@[extern "pgtest_server_start"]
private opaque startRaw : IO String

/-- Start (or attach to) the shared PostgreSQL test container, create an isolated schema, and return its connection URL. -/
public def start : IO String :=
  startRaw

end AppFrame.Runner.PgtestServer
