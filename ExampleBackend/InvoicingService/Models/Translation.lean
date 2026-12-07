module

public import AppFrame

open AppFrame
open AppFrame.Repository.Insertable

namespace InvoicingService

/-- Translation lookup table keyed by `(language, key)`.

The primary key columns do not follow the default `id` / `*Id` naming convention,
so `@[db_primary_key ...]` declares them explicitly for `deriving DbTable` and
`deriving DbInsertable`. -/
@[db_primary_key (language, key)]
public structure Translation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbInsertable

end InvoicingService
