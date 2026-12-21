module

public import AppFrame.Repository.Deleteable.Contract

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Schema.Core
public import AppFrame.Validation.Core

namespace AppFrame.Repository.Deleteable

open AppFrame.Sql (PlanError SqlRow SqlTypeKind SqlValue TableSchema)
open AppFrame.Repository (Statement WritePlan)

/-- Typeclass associating a `DbTable` model `M` with its derived delete identifier
(`M.Delete`, aliasing `M.PK`/`M.PKV` when there are no separate write guards, or a dedicated
structure with optional separate write-guard fields), its `Deleteable.Key M` (`M.PK`),
JSON/Schema/Validation instances, and SQL encoding/decoding. -/
public class Deleteable (M : Type) where
  entityName : String
  table : TableSchema
  pkColumns : List (String × SqlTypeKind)
  writeGuardColumns : List (String × SqlTypeKind)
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
  encodePk : Delete → Array SqlValue
  encodeWriteGuards : Delete → Array (Option SqlValue)
  encodeVersion? : Delete → Option SqlValue
  decodeKey : SqlRow → Except String Key
  decodeRow : SqlRow → Except String M

public instance {M : Type} [Deleteable M] : Lean.FromJson (Deleteable.Delete M) :=
  Deleteable.deleteFromJson

public instance {M : Type} [Deleteable M] : Lean.ToJson (Deleteable.Delete M) :=
  Deleteable.deleteToJson

public instance {M : Type} [Deleteable M] : AppFrame.Validation.Validatable (Deleteable.Delete M) :=
  Deleteable.deleteValidatable

public instance {M : Type} [Deleteable M] : AppFrame.Schema.Schema (Deleteable.Delete M) :=
  Deleteable.deleteSchema

public instance {M : Type} [Deleteable M] : Lean.ToJson (Deleteable.Key M) :=
  Deleteable.keyToJson

public instance {M : Type} [Deleteable M] : Lean.FromJson (Deleteable.Key M) :=
  Deleteable.keyFromJson

public instance {M : Type} [Deleteable M] : AppFrame.Schema.Schema (Deleteable.Key M) :=
  Deleteable.keySchema

public instance {M : Type} [Deleteable M] : BEq (Deleteable.Key M) :=
  Deleteable.keyBeq

/-- Validate batch preconditions (non-empty, `maxBatchSize`, and no duplicate keys in the request). -/
public def checkBatchPreconditions {M : Type} [Deleteable M]
    (deletes : Array (Deleteable.Delete M)) (limits : DeleteLimits := {}) :
    Except DeleteError Unit := do
  if deletes.isEmpty then
    throw .emptyBatch
  if deletes.size > limits.maxBatchSize then
    throw (.batchTooLarge deletes.size limits.maxBatchSize)
  let mut seen : Array (Deleteable.Key M) := #[]
  for item in deletes do
    let k := Deleteable.extractKey (M := M) item
    if seen.contains k then
      throw (.duplicateKey (Deleteable.keyToString (M := M) k))
    seen := seen.push k

end AppFrame.Repository.Deleteable
