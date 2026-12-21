module

public import AppFrame.Repository.Deleteable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Deleteable

open AppFrame.Sql (Backend ColumnStorage PlanError SqlRow SqlValue TableSchema)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` on backend `b` with its derived delete identifier
(`M.Delete`, aliasing `M.PK`/`M.PKV` when there are no separate write guards, or a dedicated
structure with optional separate write-guard fields), its `Deleteable.Key b M` (`M.PK`),
JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Deleteable (b : Backend) (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × Except String ColumnStorage)
  writeGuardColumns : List (String × Except String ColumnStorage)
  versionColumn : Option String
  Delete : Type
  Key : Type
  deleteFromJson : Lean.FromJson Delete
  deleteToJson : Lean.ToJson Delete
  deleteValidatable : AppFrame.Validation.Validatable Delete
  deleteSchema : AppFrame.Schema.Schema Delete
  keyToJson : Lean.ToJson Key
  keyFromJson : Lean.FromJson Key
  keySchema : AppFrame.Schema.Schema Key
  keyBeq : BEq Key
  keyToString : Key → String
  extractKey : Delete → Key
  extractKeyFromRow : M → Option Key
  extractWriteGuardJson? : Delete → String → Option Lean.Json
  encodePk : Delete → Except String (Array SqlValue)
  encodeWriteGuards : Delete → Except String (Array (Option SqlValue))
  encodeVersion? : Delete → Except String (Option SqlValue)
  decodeKey : SqlRow → Except String Key
  decodeRow : SqlRow → Except String M

public instance {b : Backend} {M : Type} [Deleteable b M] : Lean.FromJson (Deleteable.Delete b M) :=
  Deleteable.deleteFromJson

public instance {b : Backend} {M : Type} [Deleteable b M] : Lean.ToJson (Deleteable.Delete b M) :=
  Deleteable.deleteToJson

public instance {b : Backend} {M : Type} [Deleteable b M] : AppFrame.Validation.Validatable (Deleteable.Delete b M) :=
  Deleteable.deleteValidatable

public instance {b : Backend} {M : Type} [Deleteable b M] : AppFrame.Schema.Schema (Deleteable.Delete b M) :=
  Deleteable.deleteSchema

public instance {b : Backend} {M : Type} [Deleteable b M] : Lean.ToJson (Deleteable.Key b M) :=
  Deleteable.keyToJson

public instance {b : Backend} {M : Type} [Deleteable b M] : Lean.FromJson (Deleteable.Key b M) :=
  Deleteable.keyFromJson

public instance {b : Backend} {M : Type} [Deleteable b M] : AppFrame.Schema.Schema (Deleteable.Key b M) :=
  Deleteable.keySchema

public instance {b : Backend} {M : Type} [Deleteable b M] : BEq (Deleteable.Key b M) :=
  Deleteable.keyBeq

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {b : Backend} {M : Type} [Deleteable b M]
    (deletes : Array (Deleteable.Delete b M)) (limits : DeleteLimits := {}) :
    Except DeleteError Unit := do
  if deletes.isEmpty then
    throw .emptyBatch
  if deletes.size > limits.maxBatchSize then
    throw (.batchTooLarge deletes.size limits.maxBatchSize)
  let mut seen : Array (Deleteable.Key b M) := #[]
  for item in deletes do
    let k := Deleteable.extractKey (b := b) (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Deleteable.keyToString (b := b) (M := M) k))
    seen := seen.push k

end AppFrame.Repository.Deleteable
