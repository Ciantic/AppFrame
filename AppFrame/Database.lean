module

public import AppFrame.Db
public import AppFrame.Database.Schema
public import AppFrame.State.Core

namespace AppFrame

/-- A physical state field. The slot stays the same when a transaction replaces the pool. -/
public structure Database (slot : Lean.Name) (backend : Sql.Backend) (schemas : List (ServiceSchema backend)) where
  private mk ::
  db : Db backend

/-- The only database dependency visible to a service operation. -/
public structure DbFor {backend : Sql.Backend} (schema : ServiceSchema backend) where
  private mk ::
  db : Db backend

/-- Use one validated schema for DDL, route registration and pool initialization. -/
public class DatabaseSpec (D : Type) where
  backend : Sql.Backend
  dialect : Sql.Dialect backend
  schema : Except String (ServiceSchema backend)

public instance {slot b ss} [DatabaseDialect b] : DatabaseSpec (Database slot b ss) where
  backend := b
  dialect := DatabaseDialect.dialect (backend := b)
  schema := ServiceSchema.combine ss |>.validate (slot := slot)
    (defaultSchema := DatabaseDialect.defaultSchema b)

namespace Database

variable {slot : Lean.Name} {backend : Sql.Backend} {schemas : List (ServiceSchema backend)}

public def schema (D : Type) [DatabaseSpec D] := DatabaseSpec.schema (D := D)

public def tables (D : Type) [DatabaseSpec D] := (schema D).map (·.tables)

public def dialect (D : Type) [DatabaseSpec D] := DatabaseSpec.dialect (D := D)

public def ofDb [DatabaseDialect backend] (db : Db backend) :
    Except String (Database slot backend schemas) := do
  discard <| schema (Database slot backend schemas)
  return ⟨db⟩

public def forSchema {schema : ServiceSchema backend} (self : Database slot backend schemas)
    (_ : schema ∈ schemas) : DbFor schema :=
  ⟨self.db⟩

end Database

namespace DbFor

variable {backend : Sql.Backend} {schema : ServiceSchema backend}

public def query (self : DbFor schema) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.query sql params

public def execute (self : DbFor schema) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.execute sql params

public def queryRaw (self : DbFor schema) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.queryRaw sql params

public def executeRaw (self : DbFor schema) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.executeRaw sql params

end DbFor

/-- A service binding reads current request state, including any pinned transaction. -/
public class DatabaseBinding (S : Type) {b : Sql.Backend} (schema : ServiceSchema b) where
  key : Lean.Name
  get : S → DbFor schema
  definition : Except String (ServiceSchema b)

public instance {S : Type} {b : Sql.Backend} {schema : ServiceSchema b} [binding : DatabaseBinding S schema] :
    State.FromState S (DbFor schema) where
  fromState := binding.get

public instance {E S : Type} {b : Sql.Backend} {schema : ServiceSchema b} [binding : DatabaseBinding S schema] :
    DatabaseBinding (State.WithCtx E S) schema where
  key := binding.key
  get w := binding.get w.inner
  definition := binding.definition

/-- Route planning and execution share one service selection. -/
public structure RouteDatabase (S : Type) (b : Sql.Backend) where
  private mk ::
  key : Lean.Name
  target : Sql.Dialect b
  get : S → Db b
  definition : Option (Except String (ServiceSchema b))

public def RouteDatabase.service {S : Type} {b : Sql.Backend} (schema : ServiceSchema b)
    [binding : DatabaseBinding S schema] [DatabaseDialect b] : RouteDatabase S b :=
  ⟨binding.key, DatabaseDialect.dialect (backend := b), fun s => (binding.get s).db, some binding.definition⟩

/-- Explicit adapter for a single runtime-selected dialect. -/
public def RouteDatabase.single {S : Type} {b : Sql.Backend} [State.FromState S (Db b)] (target : Sql.Dialect b) :
    RouteDatabase S b :=
  ⟨``Db, target, State.FromState.fromState, none⟩

public def RouteDatabase.checkTable {S : Type} {b : Sql.Backend} (self : RouteDatabase S b)
    (table : Sql.TableSchema) : Except Sql.PlanError Unit := do
  if let some result := self.definition then
    unless (← result.mapError Sql.PlanError.invalidPlan).tables.contains table do
      throw (.invalidPlan s!"Table '{table.name}' is unavailable to {self.key}")

public def RouteDatabase.checkSubquery {S : Type} {b : Sql.Backend} (self : RouteDatabase S b)
    (source : Repository.Queryable.QuerySource) : Except Sql.PlanError Unit := do
  if let some result := self.definition then
    let schema ← result.mapError Sql.PlanError.invalidPlan
    let declared := schema.objects.any fun
      | .querySource other => other == source
      | .tableSchema _ => false
    unless declared do
      throw (.invalidPlan s!"Undeclared SQL subquery '{source.name}' for {self.key}")

/-- Type-erased `Db b` for storing heterogeneous backends in `DatabaseSlot`. -/
public structure AnyDb where
  backend : Sql.Backend
  db : Db backend

/-- One transaction owner for every service key on this field. -/
public structure DatabaseSlot (S : Type) where
  name : Lean.Name
  keys : List Lean.Name
  get : S → AnyDb
  replace : S → AnyDb → IO S

/-- Derive after State.Stateful to associate service keys with transaction owners. -/
public class DatabaseState (S : Type) where
  slots : List (DatabaseSlot S)

@[instance_reducible] public def DatabaseState.single {b : Sql.Backend} (S : Type)
    [State.FromState S (Db b)] [State.SetState S (Db b)] : DatabaseState S where
  slots := [⟨``Db, [``Db],
    fun s => ⟨b, State.FromState.fromState s⟩,
    fun s anyDb => do
      if h : anyDb.backend = b then
        return State.SetState.setState s (h ▸ anyDb.db)
      throw <| IO.userError s!"Wrong transaction backend for Db"⟩]

public instance {E S : Type} [DatabaseState S] : DatabaseState (State.WithCtx E S) where
  slots := (DatabaseState.slots (S := S)).map fun slot =>
    ⟨slot.name, slot.keys, fun w => slot.get w.inner,
      fun w db => do return { w with inner := ← slot.replace w.inner db }⟩

/-- Build the projection and transaction replacement from the same field. -/
public def DatabaseSlot.ofField (S : Type) (slot : Lean.Name) (b : Sql.Backend)
    (ss : List (ServiceSchema b))
    [State.FromState S (Database slot b ss)] [State.SetState S (Database slot b ss)] (keys : List Lean.Name) :
    DatabaseSlot S where
  name := slot
  keys := keys
  get s := ⟨b, (State.FromState.fromState s : Database slot b ss).db⟩
  replace s anyDb := do
    if h : anyDb.backend = b then
      return State.SetState.setState s (show Database slot b ss from ⟨h ▸ anyDb.db⟩)
    throw <| IO.userError s!"Wrong transaction backend for {slot}"

@[instance_reducible] public def DatabaseBinding.ofField (S : Type) {b : Sql.Backend} (schema : ServiceSchema b)
    (slot : Lean.Name) (ss : List (ServiceSchema b)) (key : Lean.Name)
    [DatabaseDialect b] [State.FromState S (Database slot b ss)] (h : schema ∈ ss) :
    DatabaseBinding S schema where
  key := key
  get s := (State.FromState.fromState s : Database slot b ss).forSchema h
  definition := Database.schema (Database slot b ss)

end AppFrame
