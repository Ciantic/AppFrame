module

public import AppFrame.Db
public import AppFrame.Database.Schema
public import AppFrame.State.Core

namespace AppFrame

/-- A physical state field. The slot stays the same when a transaction replaces the pool. -/
public structure Database (slot : Lean.Name) (backend : Sql.Backend) (schemas : List ServiceSchema) where
  private mk ::
  db : Db
  valid : db.target.backend = backend

/-- The only database dependency visible to a service operation. -/
public structure DbFor (schema : ServiceSchema) (backend : Sql.Backend) where
  private mk ::
  db : Db
  valid : db.target.backend = backend

/-- Use one validated schema for DDL, route registration and pool initialization. -/
public class DatabaseSpec (D : Type) where
  dialect : Sql.Dialect
  schema : Except String ServiceSchema

public instance {slot b ss} [DatabaseDialect b] : DatabaseSpec (Database slot b ss) where
  dialect := DatabaseDialect.dialect b
  schema := ServiceSchema.combine ss |>.validate (slot := slot)
    (defaultSchema := DatabaseDialect.defaultSchema b)

namespace Database

variable {slot : Lean.Name} {backend : Sql.Backend} {schemas : List ServiceSchema}

public def schema (D : Type) [DatabaseSpec D] := DatabaseSpec.schema D

public def tables (D : Type) [DatabaseSpec D] := (schema D).map (·.tables)

public def dialect (D : Type) [DatabaseSpec D] := DatabaseSpec.dialect D

public def ofDb [DatabaseDialect backend] (db : Db) :
    Except String (Database slot backend schemas) := do
  if h : db.target.backend = backend then
    discard <| schema (Database slot backend schemas)
    return ⟨db, h⟩
  else
    throw s!"Database {slot} requires {backend}, got {db.target.backend}"

public def forSchema {schema : ServiceSchema} (self : Database slot backend schemas)
    (_ : schema ∈ schemas) : DbFor schema backend :=
  ⟨self.db, self.valid⟩

end Database

namespace DbFor

variable {schema : ServiceSchema} {backend : Sql.Backend}

public def query (self : DbFor schema backend) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.query sql params

public def execute (self : DbFor schema backend) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.execute sql params

public def queryRaw (self : DbFor schema backend) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.queryRaw sql params

public def executeRaw (self : DbFor schema backend) (sql : String) (params : Array Sql.SqlValue := #[]) :=
  self.db.executeRaw sql params

end DbFor

/-- A service binding reads current request state, including any pinned transaction. -/
public class DatabaseBinding (S : Type) (schema : ServiceSchema) (backend : outParam Sql.Backend) where
  key : Lean.Name
  get : S → DbFor schema backend
  definition : Except String ServiceSchema

public instance {S : Type} {schema : ServiceSchema} {b : Sql.Backend} [binding : DatabaseBinding S schema b] :
    State.FromState S (DbFor schema b) where
  fromState := binding.get

public instance {E S : Type} {schema : ServiceSchema} {b : Sql.Backend} [binding : DatabaseBinding S schema b] :
    DatabaseBinding (State.WithCtx E S) schema b where
  key := binding.key
  get w := binding.get w.inner
  definition := binding.definition

/-- Route planning and execution share one service selection. -/
public structure RouteDatabase (S : Type) where
  private mk ::
  key : Lean.Name
  target : Sql.Dialect
  get : S → Db
  definition : Option (Except String ServiceSchema)

public def RouteDatabase.service {S : Type} (schema : ServiceSchema) {b : Sql.Backend}
    [binding : DatabaseBinding S schema b] [DatabaseDialect b] : RouteDatabase S :=
  ⟨binding.key, DatabaseDialect.dialect b, fun s => (binding.get s).db, some binding.definition⟩

/-- Explicit adapter for a single runtime-selected dialect. -/
public def RouteDatabase.single {S : Type} [State.FromState S Db] (target : Sql.Dialect) :
    RouteDatabase S :=
  ⟨``Db, target, State.FromState.fromState, none⟩

public def RouteDatabase.checkTable {S : Type} (self : RouteDatabase S)
    (table : Sql.TableSchema) : Except Sql.PlanError Unit := do
  if let some result := self.definition then
    unless (← result.mapError Sql.PlanError.invalidPlan).tables.contains table do
      throw (.invalidPlan s!"Table '{table.name}' is unavailable to {self.key}")

public def RouteDatabase.checkSubquery {S : Type} (self : RouteDatabase S)
    (source : Repository.Queryable.QuerySource) : Except Sql.PlanError Unit := do
  if let some result := self.definition then
    let schema ← result.mapError Sql.PlanError.invalidPlan
    let declared := schema.objects.any fun
      | .querySource other _ => other == source
      | .tableSchema _ => false
    unless declared do
      throw (.invalidPlan s!"Undeclared SQL subquery '{source.name}' for {self.key}")

/-- One transaction owner for every service key on this field. -/
public structure DatabaseSlot (S : Type) where
  name : Lean.Name
  keys : List Lean.Name
  get : S → Db
  replace : S → Db → IO S

/-- Derive after State.Stateful to associate service keys with transaction owners. -/
public class DatabaseState (S : Type) where
  slots : List (DatabaseSlot S)

@[instance_reducible] public def DatabaseState.single (S : Type) [State.FromState S Db] [State.SetState S Db] :
    DatabaseState S where
  slots := [⟨``Db, [``Db], State.FromState.fromState, fun s db => pure (State.SetState.setState s db)⟩]

public instance {E S : Type} [DatabaseState S] : DatabaseState (State.WithCtx E S) where
  slots := (DatabaseState.slots (S := S)).map fun slot =>
    ⟨slot.name, slot.keys, fun w => slot.get w.inner,
      fun w db => do return { w with inner := ← slot.replace w.inner db }⟩

/-- Build the projection and transaction replacement from the same field. -/
public def DatabaseSlot.ofField (S : Type) (slot : Lean.Name) (b : Sql.Backend)
    (ss : List ServiceSchema)
    [State.FromState S (Database slot b ss)] [State.SetState S (Database slot b ss)] (keys : List Lean.Name) :
    DatabaseSlot S where
  name := slot
  keys := keys
  get s := (State.FromState.fromState s : Database slot b ss).db
  replace s db := do
    if h : db.target.backend = b then
      return State.SetState.setState s (show Database slot b ss from ⟨db, h⟩)
    throw <| IO.userError s!"Wrong transaction backend for {slot}"

@[instance_reducible] public def DatabaseBinding.ofField (S : Type) (schema : ServiceSchema) (slot : Lean.Name)
    (b : Sql.Backend) (ss : List ServiceSchema) (key : Lean.Name)
    [DatabaseDialect b] [State.FromState S (Database slot b ss)] (h : schema ∈ ss) :
    DatabaseBinding S schema b where
  key := key
  get s := (State.FromState.fromState s : Database slot b ss).forSchema h
  definition := Database.schema (Database slot b ss)

end AppFrame
