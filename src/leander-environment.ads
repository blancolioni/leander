with Leander.Calculus;
with Leander.Core.Binding_Groups;
with Leander.Core.Predicates;
with Leander.Core.Schemes;
with Leander.Core.Type_Classes;
with Leander.Core.Type_Env;
with Leander.Core.Type_Instances;
with Leander.Core.Types;
with Leander.Data_Types;
with Leander.Names;

package Leander.Environment is

   type Abstraction is interface
     and Leander.Core.Type_Classes.Class_Environment;

   type Reference is access all Abstraction'Class;

   type Constant_Reference is access constant Abstraction'Class;

   type Type_Class_Array is
     array (Positive range <>) of Leander.Core.Type_Classes.Reference;

   type Data_Type_Array is
     array (Positive range <>) of Leander.Data_Types.Reference;

   type Element_Class is
     (Type_Constructor, Constructor, Variable_Binding,
      Class_Binding);

   type Export_Space is (Type_Names, Value_Names);
   --  An export list speaks about two namespaces (Haskell 2010, section
   --  5.2): type constructors and classes, and values -- variables, data
   --  constructors and methods.  A type and a constructor may share a
   --  name, and exporting one says nothing about the other: "T" in a list
   --  is the type alone, and its constructors need "T(..)" (#140).

   function Name (This : Abstraction) return String is abstract;

   type Reference_Array is array (Positive range <>) of Reference;

   function Imported (This : Abstraction) return Reference_Array
   is abstract;
   --  The environments This imports, in the order it imported them.

   function Exists
     (This  : Abstraction;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean
      is abstract;
   --  Whether Name is in this module's own tables: what the module may
   --  write.

   function Reaches
     (This  : Abstraction;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean
      is abstract;
   --  Whether Name can be found for code this module compiles: it Exists
   --  here, or a module this one imports reaches it (#208).  Compiled
   --  code names a type, constructor or class by its declaring module's
   --  own name, which a qualified import never puts in the importer's
   --  tables, and which an inherited name may not be under either.  So
   --  the lookups below follow the imports when the tables lack it, as
   --  Get_Bound_Calculus does for values.  Exists stays the scope check.

   function Type_Env
     (This : Abstraction)
      return Leander.Core.Type_Env.Reference
      is abstract;

   function Constructor
     (This : Abstraction;
      Name : Leander.Names.Leander_Name)
      return Leander.Core.Schemes.Reference
      is abstract
     with Pre'Class => This.Reaches (Name, Constructor);

   function Constructor
     (This : Abstraction'Class;
      Name : String)
      return Leander.Core.Schemes.Reference
   is (This.Constructor (Leander.Names.To_Leander_Name (Name)));

   function Constructor
     (This : Abstraction;
      Name : Leander.Names.Leander_Name)
      return Leander.Calculus.Tree
      is abstract
     with Pre'Class => This.Reaches (Name, Constructor);

   function Con_Data_Type
     (This : Abstraction;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference
      is abstract
     with Pre'Class => This.Reaches (Leander.Names.Leander_Name (Id),
                                     Constructor);

   function Data_Type
     (This : Abstraction;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference
      is abstract
     with Pre'Class => This.Reaches (Leander.Names.Leander_Name (Id),
                                     Type_Constructor);

   function Label_Data_Type
     (This  : Abstraction;
      Label : String)
      return Leander.Data_Types.Reference
      is abstract;
   --  The data type in scope that has a field labelled Label, or null
   --  (Haskell 2010, section 4.2.1; #33).

   procedure Bindings
     (This   : in out Abstraction;
      Groups : Leander.Core.Binding_Groups.Reference)
   is abstract;

   procedure Data_Type
     (This   : in out Abstraction;
      DT     : Leander.Data_Types.Reference)
   is abstract;

   procedure Type_Class
     (This  : in out Abstraction;
      Class : Leander.Core.Type_Classes.Reference)
   is abstract;

   procedure Type_Instance
     (This          : in out Abstraction;
      Class_Id      : Leander.Core.Conid;
      Constraints   : Leander.Core.Predicates.Predicate_Array;
      Instance_Type : Leander.Core.Types.Reference;
      Bindings      : Leander.Core.Binding_Groups.Reference)
   is abstract;

   type Import_Visibility is (All_Names, Only_Names, Except_Names, No_Names);
   --  What an import declaration makes available unqualified: everything
   --  (a plain import), just a list, everything but a list (hiding), or
   --  nothing at all (qualified).

   procedure Import
     (This    : in out Abstraction;
      Env     : not null access Abstraction'Class;
      Mode    : Import_Visibility := All_Names;
      Types   : Leander.Names.Name_Array := [];
      Values  : Leander.Names.Name_Array := [])
   is abstract;
   --  Bring Env into scope. Env's own declarations always arrive under
   --  their canonical names, so that they can be reached with a qualifier
   --  whatever the import says, and additionally under their bare names
   --  when Mode and the list make them visible unqualified. The list is
   --  in two parts, as an export list is: Types speaks about Env's type
   --  constructors and classes, and Values about its values, constructors
   --  and methods (#144). Nothing is ever
   --  removed: a name this import does not make visible is simply never
   --  inserted bare, which is what makes writing it bare fail.

   procedure Foreign_Import
     (This         : in out Abstraction;
      Name         : String;
      Foreign_Name : String;
      Signature    : Leander.Core.Types.Reference)
   is abstract;

   --  A foreign export (ADR 0004): a name a host looks up, the binding of
   --  This that it calls, and its type. The binding is compiled from the
   --  declaration, which checks the entity against the type. A module's
   --  exports include those of the modules it imports, and an export's
   --  name is unique among them.

   procedure Foreign_Export
     (This      : in out Abstraction;
      Name      : String;
      Binding   : String;
      Signature : Leander.Core.Types.Reference)
   is abstract
     with Pre'Class => not This.Has_Foreign_Export (Name);
   --  Record that This offers the export Name, compiled to its own
   --  binding Binding, of type Signature: monomorphic, and with its
   --  synonyms expanded.

   function Has_Foreign_Export
     (This : Abstraction;
      Name : String)
      return Boolean
      is abstract;

   function Foreign_Export_Binding
     (This : Abstraction;
      Name : String)
      return String
      is abstract
     with Pre'Class => This.Has_Foreign_Export (Name);
   --  The key the machine links the export's binding under.

   function Foreign_Export_Type
     (This : Abstraction;
      Name : String)
      return Leander.Core.Types.Reference
      is abstract
     with Pre'Class => This.Has_Foreign_Export (Name);

   function Foreign_Export_Module
     (This : Abstraction;
      Name : String)
      return String
      is abstract
     with Pre'Class => This.Has_Foreign_Export (Name);
   --  The module that declared the export.

   function Foreign_Export_Names
     (This : Abstraction)
      return Leander.Names.Name_Array
      is abstract;
   --  Every export of This, its imports' included, in no particular order.

   procedure Set_Default_Types
     (This  : in out Abstraction;
      Types : Leander.Core.Types.Type_Array)
   is abstract;
   --  This module's default declaration (Haskell 2010, section 4.3.4),
   --  which Elaborate resolves its ambiguous types by.  It says nothing
   --  about any other module, nor about an expression evaluated in this
   --  one, so an image does not carry it.

   procedure Set_Scheme
     (This   : in out Abstraction;
      Name   : String;
      Scheme : Leander.Core.Schemes.Reference)
   is abstract;
   --  Record Name's already-known Scheme (e.g. decoded from a loaded
   --  module image's Annotations) without touching Values -- unlike
   --  Foreign_Import, this makes no claim about how Name's value is
   --  bound, only what its type is. Get_Bound_Calculus is unaffected: it
   --  still compiles Name from Bindings on first use if nothing else
   --  (a pre-loaded Skit binding) short-circuits that first.

   procedure Elaborate
     (This : in out Abstraction)
   is abstract;

   function Variable_Binding_Exists
     (This : Abstraction;
      Name : String)
      return Boolean
      is abstract;

   function Value_Names
     (This : Abstraction)
      return Leander.Names.Name_Array
      is abstract;
   --  Every top-level name bound in This (Values), for module dumping. This
   --  is deliberately narrower than Type_Env's Ids: Type_Env accumulates
   --  every variable inference ever assigned a type -- including local
   --  lambda- and pattern-bound names from within a binding's own body --
   --  not just this module's public top-level bindings.

   function Declares
     (This : Abstraction;
      Name : String)
      return Boolean
      is abstract;
   --  Whether Name is one of this module's own declarations rather than
   --  something it inherited through an Import. The maps themselves
   --  cannot answer this: Import copies into them, so by the time anyone
   --  asks, an inherited name looks exactly like a declared one.

   procedure Type_Synonym
     (This : in out Abstraction;
      Name : String)
      is abstract;
   --  Record that this module declares the type synonym Name. The
   --  process's synonym table (Leander.Core.Type_Synonyms) holds its
   --  definition under Canonical_Name (Name) (#164).

   function Synonym_Key
     (This : Abstraction;
      Name : String)
      return String
      is abstract;
   --  The key the synonym table holds the synonym this module may write
   --  as Name under: one it declares, or one an import brought in, bare
   --  or qualified as the import allows. "" when Name is no synonym here.
   --  A synonym is a type name, so Import passes it on as it does a data
   --  type, and an import or export list names it the same way.

   function Own_Synonyms
     (This : Abstraction)
      return Leander.Names.Name_Array
      is abstract;
   --  The synonyms this module declares itself, for its image to carry.

   procedure Start_Exports (This : in out Abstraction) is abstract;
   procedure Add_Export
     (This  : in out Abstraction;
      Name  : String;
      Space : Export_Space)
      is abstract;
   --  Record that this module has an export list, and add one name to it.
   --  A module that never calls Start_Exports exports everything it
   --  declares, which is Haskell's default for a module with no list.
   --  These must be called only once the declarations are in: "T(..)"
   --  cannot name its constructors, and an export naming something the
   --  module never declared cannot be spotted, any earlier.

   procedure Add_Reexport
     (This  : in out Abstraction;
      Name  : String;
      Key   : String;
      Space : Export_Space)
      is abstract;
   --  Record that the export list names Name, which this module imported
   --  rather than declared, in Space (Haskell 2010, section 5.2; #168).
   --  Key is the key this module holds it under.  An importer gets it
   --  under Name, as the import allows, and under the key its declaring
   --  module gave it (Origin), never under one of this module's own.

   function Reexported_Names
     (This  : Abstraction;
      Space : Export_Space)
      return Leander.Names.Name_Array
      is abstract;
   --  Every name Add_Reexport recorded in Space, for an image to carry
   --  (#167).

   function Reexport_Key
     (This  : Abstraction;
      Name  : String;
      Space : Export_Space)
      return String
      is abstract;
   --  The Key Add_Reexport recorded for Name in Space.

   function Holds
     (This  : Abstraction;
      Name  : String;
      Space : Export_Space)
      return Boolean
      is abstract;
   --  Whether this module's tables have Name in Space: a type, a synonym
   --  or a class for Type_Names, a constructor or a value for
   --  Value_Names.  What the module may write, whether it declared it or
   --  imported it.

   function Origin
     (This  : Abstraction;
      Key   : String;
      Space : Export_Space)
      return String
      is abstract;
   --  The key an importer of this module holds the entity this module
   --  holds under Key: its declaring module's Canonical_Name.  For an
   --  imported entity that is recorded when the import inserts its bare
   --  name; a key with nothing recorded is its own origin.

   function Export_Key
     (This  : Abstraction;
      Name  : String;
      Space : Export_Space)
      return String
      is abstract;
   --  The key an importer holds Name, as this module exports it, under:
   --  Canonical_Name for one of this module's own declarations, Origin for
   --  a re-export.  What "M.name" resolves to.

   function Is_Exported
     (This  : Abstraction;
      Name  : String;
      Space : Export_Space)
      return Boolean
      is abstract;
   --  Whether another module may see Name in Space. Always False for a machine
   --  primitive, which is an FFI symbol rather than a Haskell entity, and
   --  always True for built-in syntax and for the synthetic names that
   --  dictionary passing resolves by string.

   function Exports_Everything (This : Abstraction) return Boolean
      is abstract;
   --  True when this module wrote no export list, and so exports all of
   --  its own declarations. Distinct from an empty list, which exports
   --  nothing.

   function Export_Names
     (This  : Abstraction;
      Space : Export_Space)
      return Leander.Names.Name_Array
      is abstract;
   --  The names in Space the module's export list mentions, once
   --  expanded. Empty when Exports_Everything, which is not the same as
   --  an empty list.

   function Canonical_Name
     (This : Abstraction;
      Name : String)
      return String
      is abstract;
   --  The key another module sees Name under once it has imported this
   --  one: "<module>." & Name, the Prelude's included (#166), except for
   --  built-in syntax and synthetic names, which are Name itself.

   function Local_Name
     (This : Abstraction;
      Name : String)
      return String
      is abstract;
   --  The inverse of Canonical_Name: strip this module's own prefix from
   --  Name when it carries one, so that an importer holding a canonical
   --  key can ask the exporting module about it under the name that
   --  module knows. Names belonging to anything else pass through.

   function Link_Name
     (This : Abstraction;
      Name : String)
      return String
      is abstract;
   --  The name the machine binds the value Name refers to, where Name is
   --  a reference this module's compiled code makes without binding it
   --  (#166): the declaring module's Canonical_Name, for this module's
   --  own declarations and for what its imports brought in bare alike.
   --  A name that already is one, built-in syntax and synthetic names
   --  pass through.  So two modules' declarations of one name are bound
   --  apart, and each module's code reaches the one it means.

   function Declared_Names
     (This : Abstraction)
      return Leander.Names.Name_Array
      is abstract;
   --  Every name this module declares itself, across all namespaces.

   function Own_Classes
     (This : Abstraction)
      return Type_Class_Array
      is abstract;

   function Own_Data_Types
     (This : Abstraction)
      return Data_Type_Array
      is abstract;

   function Own_Instances
     (This : Abstraction)
      return Leander.Core.Type_Instances.Reference_Array
      is abstract;
   --  This module's own classes/data types/instance facts (not ones
   --  inherited via Import), for Dump_Module to encode into a module's
   --  .skix image alongside its ordinary value exports.

   function Get_Bound_Calculus
     (This             : in out Abstraction;
      Variable_Binding : String)
      return Leander.Calculus.Tree
      is abstract
     with Pre'Class => This.Variable_Binding_Exists (Variable_Binding);

   function New_Environment (Name : String) return Reference;
   function Boot_Environment return Reference;

end Leander.Environment;
