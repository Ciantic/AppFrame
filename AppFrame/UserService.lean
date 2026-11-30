import AppFrame.Common
import AppFrame.UserService.Primitives
import AppFrame.UserService.Models

namespace UserService

def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Tenant,
  Postgres.Table.schema User,
  Postgres.Table.schema Role,
  Postgres.Table.schema Membership,
  Postgres.Table.schema UserSession
]

end UserService
