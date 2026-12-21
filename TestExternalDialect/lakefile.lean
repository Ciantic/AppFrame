import Lake
open Lake DSL

package TestExternalDialect

require AppFrame from ".." with NameMap.empty.insert `sqlx "false"

@[default_target]
lean_exe «external-dialect» where
  root := `Main
