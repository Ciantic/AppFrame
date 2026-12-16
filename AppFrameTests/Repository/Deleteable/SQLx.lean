module

import AppFrame
import AppFrame.UserService
public import AppFrame.SQLx.Core
import AppFrame.Repository.Insertable.SQLx
import AppFrame.Repository.Deleteable.SQLx
import AppFrameTests.DbHarness
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Deleteable.SQLx

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Deleteable
open AppFrame.SQLx
open AppFrameTests.Harness

private structure DDbOrgId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DDbOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DDbOrg where
  id : DDbOrgId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

@[db_write_guard (tenantId)]
private structure DDbOrder where
  id : DDbOrderId
  tenantId : AppFrame.UserService.TenantId
  orgId : Option DDbOrgId := none
  number : Option String := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

@[db_primary_key (language, key)]
private structure DDbTranslation where
  language : String
  key : String
  value : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private def setupTables (db : Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"d_db_translations\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"d_db_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"d_db_orgs\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"d_db_orgs\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"name\" text NOT NULL UNIQUE)"
  discard <| db.execute
    "CREATE TABLE \"d_db_orders\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"orgId\" uuid NULL REFERENCES \"d_db_orgs\"(\"id\") ON DELETE RESTRICT,
      \"number\" text NULL,
      \"createdAt\" timestamptz NOT NULL DEFAULT now(),
      \"updatedAt\" timestamptz NOT NULL DEFAULT now(),
      \"deletedAt\" timestamptz NULL,
      \"version\" int8 NOT NULL DEFAULT 0
    )"
  discard <| db.execute
    "CREATE TABLE \"d_db_translations\" (
      \"language\" text NOT NULL,
      \"key\" text NOT NULL,
      \"value\" text NOT NULL,
      PRIMARY KEY (\"language\", \"key\")
    )"

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"11111111-1111-7111-8111-111111111111"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"99999999-9999-7999-8999-999999999999"⟩⟩

private def missingOrderId : DDbOrderId :=
  ⟨⟨"aaaaaaaa-aaaa-7aaa-8aaa-aaaaaaaaaaaa"⟩⟩

@[test db "Single-row hard delete removes rows regardless of deletedAt and returns PK."]
public def testSingleHardDeleteIgnoresDeletedAt (db : Db) : IO Unit := do
  setupTables db
  let nowTs ← Std.Time.Timestamp.now
  let o1 ← match ← db.insertOneReturning (M := DDbOrder) {
      tenantId := tenant1
      number := some "ORD-ACTIVE"
    } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o1 failed: {e}"
  let o2 ← match ← db.insertOneReturning (M := DDbOrder) {
      tenantId := tenant1
      number := some "ORD-SOFT-DELETED"
      deletedAt := { value := some nowTs }
    } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o2 failed: {e}"

  let pk1 ← match ← db.deleteOne (M := DDbOrder) o1.toDelete with
    | .ok k => pure k
    | .error e => throw <| IO.userError s!"deleteOne o1 failed: {e}"
  assertEq "deleted PK 1" pk1.id o1.id

  let ret2 ← match ← db.deleteOneReturning (M := DDbOrder) o2.toDelete with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"deleteOneReturning o2 failed: {e}"
  assertEq "deleted row 2 number" ret2.number (some "ORD-SOFT-DELETED")
  assertTrue "deleted row 2 still had deletedAt" ret2.deletedAt.value.isSome

  let remaining ← db.query "SELECT count(*)::int8 AS cnt FROM \"d_db_orders\""
  let cnt ← IO.ofExcept <| AppFrame.Postgres.SqlRow.get remaining[0]! "cnt" (α := Int64)
  assertEq "all rows hard-deleted" cnt 0

@[test db "Batch delete and deleteReturning preserve input order and work on composite-PK unversioned models."]
public def testBatchDeleteOrderAndCompositePk (db : Db) : IO Unit := do
  setupTables db
  let inserted ← match ← db.insertReturning (M := DDbOrder) #[
      { tenantId := tenant1, number := some "A" },
      { tenantId := tenant1, number := some "B" },
      { tenantId := tenant1, number := some "C" }
    ] with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed batch failed: {e}"
  let #[a, b, c] := inserted
    | throw <| IO.userError s!"expected 3 inserted orders, got {inserted.size}"

  -- Delete in reverse order [C, A]
  let deleted ← match ← db.deleteReturning (M := DDbOrder) #[c.toDelete, a.toDelete] with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"batch deleteReturning failed: {e}"
  let #[d0, d1] := deleted
    | throw <| IO.userError s!"expected 2 deleted orders, got {deleted.size}"
  assertEq "first returned is C" d0.id c.id
  assertEq "second returned is A" d1.id a.id

  let remaining ← db.query "SELECT \"id\" FROM \"d_db_orders\""
  assertEq "only B remains" remaining.size 1
  let remId ← IO.ofExcept <| AppFrame.Postgres.SqlRow.get remaining[0]! "id" (α := DDbOrderId)
  assertEq "remaining id is B" remId b.id

  -- Composite-PK unversioned model
  discard <| db.insert (M := DDbTranslation) #[
    { language := "en", key := "k1", value := "v1" },
    { language := "fi", key := "k1", value := "v2" }
  ]
  let trKeys ← match ← db.delete (M := DDbTranslation) #[
      { language := "fi", key := "k1" },
      { language := "en", key := "k1" }
    ] with
    | .ok ks => pure ks
    | .error e => throw <| IO.userError s!"translation delete failed: {e}"
  let #[tk0, tk1] := trKeys
    | throw <| IO.userError s!"expected 2 translation keys, got {trKeys.size}"
  assertEq "translation order 0" tk0.language "fi"
  assertEq "translation order 1" tk1.language "en"

@[test db "Stale version returns .versionConflict and rolls back entire batch; wrong tenant or missing id returns .notFound."]
public def testVersionConflictNotFoundAndRollback (db : Db) : IO Unit := do
  setupTables db
  let inserted ← match ← db.insertReturning (M := DDbOrder) #[
      { tenantId := tenant1, number := some "GOOD" },
      { tenantId := tenant1, number := some "STALE" }
    ] with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed failed: {e}"
  let #[good, stale] := inserted
    | throw <| IO.userError s!"expected 2 inserted orders, got {inserted.size}"

  -- Second item has wrong version → entire batch rolls back
  let badBatch : Array DDbOrder.Delete := #[
    good.toDelete,
    { stale.toDelete with version := { value := 99 } }
  ]
  match ← db.delete (M := DDbOrder) badBatch with
  | .error (.versionConflict _) => pure ()
  | .error e => throw <| IO.userError s!"expected versionConflict, got {e}"
  | .ok _ => throw <| IO.userError "expected versionConflict, got ok"

  let rowsAfterConflict ← db.query "SELECT count(*)::int8 AS cnt FROM \"d_db_orders\""
  let cnt1 ← IO.ofExcept <| AppFrame.Postgres.SqlRow.get rowsAfterConflict[0]! "cnt" (α := Int64)
  assertEq "both rows preserved after versionConflict rollback" cnt1 2

  -- Wrong tenantId → .notFound and rollback
  match ← db.delete (M := DDbOrder) #[good.toDelete, { stale.toDelete with tenantId := some tenant2 }] with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for wrong tenant, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound for wrong tenant, got ok"

  -- Missing id → .notFound
  match ← db.deleteOne (M := DDbOrder) { id := missingOrderId, tenantId := some tenant1, version := { value := 0 } } with
  | .error (.notFound _) => pure ()
  | .error e => throw <| IO.userError s!"expected notFound for missing id, got {e}"
  | .ok _ => throw <| IO.userError "expected notFound for missing id, got ok"

  let rowsAfterNotFound ← db.query "SELECT count(*)::int8 AS cnt FROM \"d_db_orders\""
  let cnt2 ← IO.ofExcept <| AppFrame.Postgres.SqlRow.get rowsAfterNotFound[0]! "cnt" (α := Int64)
  assertEq "both rows preserved after notFound rollback" cnt2 2

@[test db "Foreign key violation (23503) returns .foreignKeyViolation and rolls back cleanly, including inside withTx."]
public def testForeignKeyViolationAndSavepoint (db : Db) : IO Unit := do
  setupTables db
  let orgs ← match ← db.insertReturning (M := DDbOrg) #[
      { name := "OrgFree" },
      { name := "OrgReferenced" }
    ] with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed orgs failed: {e}"
  let #[orgFree, orgRef] := orgs
    | throw <| IO.userError s!"expected 2 orgs, got {orgs.size}"

  discard <| db.insert (M := DDbOrder) #[
    { tenantId := tenant1, orgId := some orgRef.id, number := some "LOCKED" }
  ]

  -- Batch deleting [orgFree, orgRef] fails on orgRef (23503) and rolls back orgFree too
  db.withTx fun txDb => do
    match ← txDb.delete (M := DDbOrg) #[orgFree.toDelete, orgRef.toDelete] with
    | .error (.foreignKeyViolation _) => pure ()
    | .error e => throw <| IO.userError s!"expected foreignKeyViolation, got {e}"
    | .ok _ => throw <| IO.userError "expected foreignKeyViolation, got ok"
    -- Verify savepoint rolled back cleanly and txDb is still usable
    let remaining ← txDb.query "SELECT count(*)::int8 AS cnt FROM \"d_db_orgs\""
    let cnt ← IO.ofExcept <| AppFrame.Postgres.SqlRow.get remaining[0]! "cnt" (α := Int64)
    assertEq "both orgs preserved after savepoint rollback" cnt 2

end AppFrameTests.Repository.Deleteable.SQLx
