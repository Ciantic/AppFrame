module

public import AppFrame.Db
public import AppFrame.State.Core

namespace AppFrame

/-- Tables contributed by one independently placeable service. -/
public class ServiceSchema (schema : Type) where
  tables : List Sql.TableSchema
  /-- Named SQL subqueries and the tables read by each one. -/
  subqueries : List (String × List Sql.TableSchema) := []

/-- Combine services in declaration order so referenced tables can be created first. -/
public class SchemaTables (schemas : List Type) where
  tables : List Sql.TableSchema
  subqueries : List (String × List Sql.TableSchema)

public instance : SchemaTables [] := ⟨[], []⟩

public instance {s : Type} {ss : List Type} [ServiceSchema s] [SchemaTables ss] :
    SchemaTables (s :: ss) :=
  ⟨ServiceSchema.tables s ++ SchemaTables.tables ss,
    ServiceSchema.subqueries s ++ SchemaTables.subqueries ss⟩

/-- A physical state field. The slot stays the same when a transaction replaces the pool. -/
public structure Database (slot : Lean.Name) (backend : Sql.Backend) (schemas : List Type) where
  private mk ::
  db : Db
  valid : db.target.backend = backend

/-- The only database dependency visible to a service operation. -/
public structure DbFor (schema : Type) (backend : Sql.Backend) where
  private mk ::
  db : Db
  valid : db.target.backend = backend

/-- Use the same validated table list for offline DDL and pool initialization. -/
public class DatabaseTables (D : Type) where
  dialect : Sql.Dialect
  tables : Except String (List Sql.TableSchema)

public instance {slot b ss} [SchemaTables ss] [DatabaseDialect b] :
    DatabaseTables (Database slot b ss) where
  dialect := DatabaseDialect.dialect b
  tables := do
    let tables := SchemaTables.tables ss
    let namespaceOf := fun (t : Sql.TableSchema) =>
      (t.schemaName.filter (· != "")).orElse fun _ => DatabaseDialect.defaultSchema b
    for table in tables do
      if (tables.filter fun t => t.name == table.name && namespaceOf t == namespaceOf table).length > 1 then
        throw s!"Duplicate table '{table.name}' in {slot}"
      for fk in table.foreignKeys do
        unless tables.any (fun t => t.name == fk.refTable && namespaceOf t == namespaceOf table) do
          throw s!"Missing table '{fk.refTable}' referenced by '{table.name}' in {slot}"
    let mut seen := []
    for (name, deps) in SchemaTables.subqueries ss do
      if seen.contains name then throw s!"Duplicate subquery '{name}' in {slot}"
      seen := name :: seen
      for dep in deps do
        unless tables.contains dep do
          throw s!"Missing table '{dep.name}' referenced by '{name}' in {slot}"
    return tables

namespace Database

variable {slot : Lean.Name} {backend : Sql.Backend} {schemas : List Type}

public def tables (D : Type) [DatabaseTables D] := DatabaseTables.tables D

public def dialect (D : Type) [DatabaseTables D] := DatabaseTables.dialect D

public def ofDb [SchemaTables schemas] [DatabaseDialect backend] (db : Db) :
    Except String (Database slot backend schemas) := do
  if h : db.target.backend = backend then
    discard <| tables (Database slot backend schemas)
    return ⟨db, h⟩
  else
    throw s!"Database {slot} requires {backend}, got {db.target.backend}"

public def forSchema {schema : Type} (self : Database slot backend schemas)
    (_ : schema ∈ schemas) : DbFor schema backend :=
  ⟨self.db, self.valid⟩

end Database

namespace DbFor

variable {schema : Type} {backend : Sql.Backend}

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
public class DatabaseBinding (S schema : Type) (backend : outParam Sql.Backend) where
  key : Lean.Name
  get : S → DbFor schema backend
  tables : Except String (List Sql.TableSchema)
  subqueries : List String

public instance {S schema : Type} {b : Sql.Backend} [binding : DatabaseBinding S schema b] :
    State.FromState S (DbFor schema b) where
  fromState := binding.get

public instance {E S schema : Type} {b : Sql.Backend} [binding : DatabaseBinding S schema b] :
    DatabaseBinding (State.WithCtx E S) schema b where
  key := binding.key
  get w := binding.get w.inner
  tables := binding.tables
  subqueries := binding.subqueries

/-- Route planning and execution share one service selection. -/
public structure RouteDatabase (S : Type) where
  private mk ::
  key : Lean.Name
  target : Sql.Dialect
  get : S → Db
  tables : Option (Except String (List Sql.TableSchema))
  subqueries : List String

public def RouteDatabase.service {S : Type} (schema : Type) {b : Sql.Backend}
    [binding : DatabaseBinding S schema b] [DatabaseDialect b] : RouteDatabase S :=
  ⟨binding.key, DatabaseDialect.dialect b, fun s => (binding.get s).db, some binding.tables, binding.subqueries⟩

/-- Explicit adapter for a single runtime-selected dialect. -/
public def RouteDatabase.single {S : Type} [State.FromState S Db] (target : Sql.Dialect) :
    RouteDatabase S :=
  ⟨``Db, target, State.FromState.fromState, none, []⟩

public def RouteDatabase.checkTable {S : Type} (self : RouteDatabase S)
    (table : Sql.TableSchema) : Except Sql.PlanError Unit := do
  if let some tables := self.tables then
    unless (← tables.mapError Sql.PlanError.invalidPlan).contains table do
      throw (.invalidPlan s!"Table '{table.name}' is unavailable to {self.key}")

public def RouteDatabase.checkSubquery {S : Type} (self : RouteDatabase S)
    (name : String) : Except Sql.PlanError Unit := do
  if let some tables := self.tables then
    discard <| tables.mapError Sql.PlanError.invalidPlan
    unless self.subqueries.contains name do
      throw (.invalidPlan s!"Undeclared SQL subquery '{name}' for {self.key}")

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
    (ss : List Type)
    [State.FromState S (Database slot b ss)] [State.SetState S (Database slot b ss)] (keys : List Lean.Name) :
    DatabaseSlot S where
  name := slot
  keys := keys
  get s := (State.FromState.fromState s : Database slot b ss).db
  replace s db := do
    if h : db.target.backend = b then
      return State.SetState.setState s (show Database slot b ss from ⟨db, h⟩)
    throw <| IO.userError s!"Wrong transaction backend for {slot}"

@[instance_reducible] public def DatabaseBinding.ofField (S schema : Type) (slot : Lean.Name)
    (b : Sql.Backend) (ss : List Type) (key : Lean.Name)
    [SchemaTables ss] [DatabaseDialect b] [State.FromState S (Database slot b ss)] (h : schema ∈ ss) :
    DatabaseBinding S schema b where
  key := key
  get s := (State.FromState.fromState s : Database slot b ss).forSchema h
  tables := Database.tables (Database slot b ss)
  subqueries := (SchemaTables.subqueries ss).map (·.1)

end AppFrame
