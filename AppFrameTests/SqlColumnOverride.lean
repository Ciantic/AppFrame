module

public import AppFrame
public import AppFrame.Postgres
public import AppFrame.Sqlite
public import AppFrame.Db
public import AppFrame.Repository.Queryable.Db
public import AppFrame.Repository.Insertable.Db
public import AppFrame.Repository.Patchable.Db
public import AppFrame.Repository.Mergeable.Db
public import AppFrame.Repository.Deleteable.Db
public import AppFrameTests.Harness
import AppFrame.Planning
import AppFrameTests.DbHarness

namespace AppFrameTests.SqlColumnOverride

open AppFrame
open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable
open AppFrameTests.Harness
open AppFrameTests.DbHarness

/-- Monetary amount stored in minor units (cents) in Lean. -/
public structure CustomMoney where
  cents : Int64
  deriving DbColumn, BEq, DecidableEq, Repr

public def formatCents (cents : Int64) : String :=
  let neg := cents < 0
  let absInt : Int := if neg then -cents.toInt else cents.toInt
  let whole := absInt / 100
  let frac := absInt % 100
  let fracStr := if frac < 10 then s!"0{frac}" else s!"{frac}"
  if neg then s!"-{whole}.{fracStr}" else s!"{whole}.{fracStr}"

public def parseCents (raw : String) : Except String Int64 := do
  let s := raw.trimAscii.toString
  if s.isEmpty then throw "empty decimal string"
  let (neg, rest) := if s.startsWith "-" then (true, (s.drop 1).toString) else (false, s)
  match rest.splitOn "." with
  | [wholeStr] =>
    let some whole := wholeStr.toNat? | throw s!"invalid whole part '{raw}'"
    let total : Int := Int.ofNat (whole * 100)
    pure (Int64.ofInt (if neg then -total else total))
  | [wholeStr, fracStr] =>
    let some whole := wholeStr.toNat? | throw s!"invalid whole part '{raw}'"
    let fracScaled ←
      if fracStr.length == 0 then pure 0
      else if fracStr.length == 1 then
        match fracStr.toNat? with
        | some d => pure (d * 10)
        | none => throw s!"invalid frac part '{raw}'"
      else if fracStr.length == 2 then
        match fracStr.toNat? with
        | some d => pure d
        | none => throw s!"invalid frac part '{raw}'"
      else throw s!"expected at most 2 decimal digits, got '{raw}'"
    let total : Int := Int.ofNat (whole * 100 + fracScaled)
    pure (Int64.ofInt (if neg then -total else total))
  | _ => throw s!"invalid decimal format '{raw}'"

/-- Override PostgreSQL storage: `numeric(19, 2)` encoded as exact decimal text. -/
public instance : SqlColumn .postgres CustomMoney where
  storage := .ok { ddlType := "numeric(19, 2)" }
  encode m := .ok (.decimal (formatCents m.cents))
  decode
    | .decimal s | .text s => CustomMoney.mk <$> parseCents s
    | other => expectMismatch "decimal" other

/-- Override SQLite storage: `INTEGER` storing raw minor units (cents). -/
public instance : SqlColumn .sqlite CustomMoney where
  storage := .ok { ddlType := "INTEGER" }
  encode m := .ok (.int64 m.cents)
  decode
    | .int64 n => .ok ⟨n⟩
    | other => expectMismatch "int64" other

@[db_query_ops {
  id : (eq, any),
  amount : (eq, gte)
}]
public structure LedgerEntry where
  id : Primitives.UuidV7
  label : String
  amount : CustomMoney
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable, BEq, Repr

@[test "Per-backend SqlColumn overrides emit different DDL and wire encodings."]
public def testOverrideDdlAndCodec : IO Unit := do
  let pgDdl ← IO.ofExcept <| (Planning.emitSchemaStatements .postgres [Table.schema (b := .postgres) LedgerEntry]).mapError (IO.userError ∘ toString)
  let sqDdl ← IO.ofExcept <| (Planning.emitSchemaStatements .sqlite [Table.schema (b := .sqlite) LedgerEntry]).mapError (IO.userError ∘ toString)
  assertTrue "Postgres DDL uses numeric(19, 2)" (pgDdl.any (·.contains "\"amount\" numeric(19, 2) NOT NULL"))
  assertTrue "SQLite DDL uses INTEGER" (sqDdl.any (·.contains "\"amount\" INTEGER NOT NULL"))

  for sample in [CustomMoney.mk 0, CustomMoney.mk 12345, CustomMoney.mk (-507), CustomMoney.mk 99] do
    let pgVal ← IO.ofExcept <| (SqlColumn.encode (b := .postgres) sample).mapError IO.userError
    let sqVal ← IO.ofExcept <| (SqlColumn.encode (b := .sqlite) sample).mapError IO.userError
    assertEq s!"Postgres wire for {sample.cents}" pgVal (.decimal (formatCents sample.cents))
    assertEq s!"SQLite wire for {sample.cents}" sqVal (.int64 sample.cents)
    let pgBack ← IO.ofExcept <| (SqlColumn.decode (b := .postgres) (α := CustomMoney) pgVal).mapError IO.userError
    let sqBack ← IO.ofExcept <| (SqlColumn.decode (b := .sqlite) (α := CustomMoney) sqVal).mapError IO.userError
    assertEq s!"Postgres roundtrip for {sample.cents}" pgBack sample
    assertEq s!"SQLite roundtrip for {sample.cents}" sqBack sample

private def runOverrideDbRoundtrip {b : Sql.Backend}
    [Table b LedgerEntry] [Queryable b LedgerEntry] [Insertable b LedgerEntry]
    [Patchable b LedgerEntry] [Mergeable b LedgerEntry] [Deleteable b LedgerEntry]
    (db : Db b)
    (insRows : Array (Insertable.Insert b LedgerEntry))
    (patchRows : Array (Patchable.Patch b LedgerEntry))
    (mergeRows : Array (Mergeable.Merge b LedgerEntry))
    (delRows : Array (Deleteable.Delete b LedgerEntry)) : IO Unit := do
  resetTables db [Table.schema (b := b) LedgerEntry]
  -- Insert
  let inserted ← IO.ofExcept <| (← db.insertReturning (b := b) (M := LedgerEntry) insRows).mapError (IO.userError ∘ toString)
  let #[ins0, ins1] := inserted
    | throw <| IO.userError s!"expected 2 inserted rows, got {inserted.size}"
  assertEq "inserted id1 amount" ins0.amount ⟨12345⟩
  assertEq "inserted id2 amount" ins1.amount ⟨-507⟩

  -- Query + filter on overridden CustomMoney column
  let filtered ← db.queryModels (LedgerEntry.query |>.filter (LedgerEntry.cols.amount.eq (⟨12345⟩ : CustomMoney)))
  let #[filt0] := filtered
    | throw <| IO.userError s!"expected 1 filtered row, got {filtered.size}"
  assertEq "filtered label" filt0.label "Invoice"
  assertEq "filtered amount" filt0.amount ⟨12345⟩

  -- Patch
  let patched ← IO.ofExcept <| (← db.patchReturning (b := b) (M := LedgerEntry) patchRows).mapError (IO.userError ∘ toString)
  let #[pat0] := patched
    | throw <| IO.userError s!"expected 1 patched row, got {patched.size}"
  assertEq "patched amount" pat0.amount ⟨99901⟩

  -- Merge (update existing id2)
  let merged ← IO.ofExcept <| (← db.mergeReturning (b := b) (M := LedgerEntry) mergeRows).mapError (IO.userError ∘ toString)
  let #[mrg0] := merged
    | throw <| IO.userError s!"expected 1 merged row, got {merged.size}"
  assertEq "merged amount" mrg0.value.amount ⟨-250⟩

  -- Delete
  let _ ← IO.ofExcept <| (← db.delete (b := b) (M := LedgerEntry) delRows).mapError (IO.userError ∘ toString)
  let remaining ← db.queryModels LedgerEntry.query
  assertEq "remaining after delete" remaining.size 0

@[test db postgres "Per-backend SqlColumn overrides roundtrip through Postgres CRUD."]
public def testOverridePostgresRoundtrip (db : Db .postgres) : IO Unit := do
  let id1 : Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-0000000000a1"⟩
  let id2 : Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-0000000000a2"⟩
  let i1 : LedgerEntry.Insert := { id := .present id1, label := "Invoice", amount := ⟨12345⟩ }
  let i2 : LedgerEntry.Insert := { id := .present id2, label := "Refund", amount := ⟨-507⟩ }
  let p1 : LedgerEntry.Patch := { id := id1, amount := .present ⟨99901⟩ }
  let m2 : LedgerEntry.Merge := { id := id2, label := "Adjusted Refund", amount := ⟨-250⟩ }
  let d1 : LedgerEntry.Delete := { id := id1 }
  let d2 : LedgerEntry.Delete := { id := id2 }
  runOverrideDbRoundtrip db #[i1, i2] #[p1] #[m2] #[d1, d2]

@[test db sqlite "Per-backend SqlColumn overrides roundtrip through SQLite CRUD."]
public def testOverrideSqliteRoundtrip (db : Db .sqlite) : IO Unit := do
  let id1 : Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-0000000000a1"⟩
  let id2 : Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-0000000000a2"⟩
  let i1 : LedgerEntry.Insert := { id := .present id1, label := "Invoice", amount := ⟨12345⟩ }
  let i2 : LedgerEntry.Insert := { id := .present id2, label := "Refund", amount := ⟨-507⟩ }
  let p1 : LedgerEntry.Patch := { id := id1, amount := .present ⟨99901⟩ }
  let m2 : LedgerEntry.Merge := { id := id2, label := "Adjusted Refund", amount := ⟨-250⟩ }
  let d1 : LedgerEntry.Delete := { id := id1 }
  let d2 : LedgerEntry.Delete := { id := id2 }
  runOverrideDbRoundtrip db #[i1, i2] #[p1] #[m2] #[d1, d2]

end AppFrameTests.SqlColumnOverride
