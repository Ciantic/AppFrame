module

public import AppFrame

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace InvoicingService

/-- Translation lookup table keyed by `(language, key)`.

The primary key columns do not follow the default `id` / `*Id` naming convention,
so `@[db_primary_key ...]` declares them explicitly for `deriving DbTable` and
`deriving DbKeys` and `deriving DbInsertable`. -/
@[db_primary_key (language, key)]
public structure Translation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable

end InvoicingService
