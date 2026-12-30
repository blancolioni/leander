with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Containers.Vectors;
with Ada.Strings.Hash;
with Ada.Strings.Unbounded;
with Leander.Core.Alts;
with Leander.Core.Binding_Groups.Inference;
with Leander.Core.Bindings;
with Leander.Core.Expressions;
with Leander.Core.Inference;
with Leander.Core.Qualified_Types;
with Leander.Core.Qualifiers;
with Leander.Core.Substitutions;
with Leander.Core.Types.Unification;
with Leander.Core.Tyvars;
with Leander.Environment.Prelude;
with Leander.Errors;
with Leander.Export_Wrappers;
with Leander.Names.Maps;
with Leander.Prelude_Names;
with Leander.Source;

package body Leander.Environment is

   package Name_Sets is
     new Ada.Containers.Indefinite_Hashed_Sets
       (Element_Type        => String,
        Hash                => Ada.Strings.Hash,
        Equivalent_Elements => "=");
   --  Haskell names are case-sensitive: the function ioError and the type
   --  IOError are two names.  So every set and map keyed by a name hashes
   --  and compares it exactly (#140, #143).

   package Tycon_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Leander.Data_Types.Reference,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=",
        "="             => Leander.Data_Types."=");

   package Type_Class_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Leander.Core.Type_Classes.Reference,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=",
        "="             => Leander.Core.Type_Classes."=");

   type Con_Record is
      record
         Scheme : Leander.Core.Schemes.Reference;
         Defn   : Leander.Calculus.Tree;
         DT     : Leander.Data_Types.Reference;
      end record;

   package Con_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Con_Record,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   package Value_Maps is
     new Leander.Names.Maps
       (Leander.Calculus.Tree, Leander.Calculus."=");

   type Value_Map_Reference is access Value_Maps.Map;

   package Import_Lists is
     new Ada.Containers.Doubly_Linked_Lists (Reference);

   type Foreign_Export_Record is
      record
         Binding   : Ada.Strings.Unbounded.Unbounded_String;
         Module    : Ada.Strings.Unbounded.Unbounded_String;
         Signature : Leander.Core.Types.Reference;
      end record;

   package Foreign_Export_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Foreign_Export_Record,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   type Instance_Record is
      record
         Element    : Leander.Core.Type_Instances.Reference;
         Bindings   : Leander.Core.Binding_Groups.Reference;
         Dictionary : Leander.Calculus.Tree;
      end record;

   package Instance_Lists is
     new Ada.Containers.Doubly_Linked_Lists (Instance_Record);

   package Instance_Maps is
     new Leander.Names.Maps (Instance_Lists.List, Instance_Lists."=");

   type Export_Sets is array (Export_Space) of Name_Sets.Set;

   package String_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => String,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   type Key_Maps is array (Export_Space) of String_Maps.Map;

   type Nullable_Type_Reference is
     access constant Leander.Core.Types.Instance'Class;

   package Default_Type_Vectors is
     new Ada.Containers.Vectors (Positive, Nullable_Type_Reference);

   type Instance is new Abstraction with
      record
         Name                  : Leander.Names.Leander_Name;
         Imports               : Import_Lists.List;
         Tycons                : Tycon_Maps.Map;
         Cons                  : Con_Maps.Map;
         Bindings              : Leander.Core.Binding_Groups.Reference;
         Values                : Value_Map_Reference;
         Context               : Leander.Core.Inference.Inference_Context;
         Type_Env              : Leander.Core.Type_Env.Reference;
         Classes               : Type_Class_Maps.Map;
         Instances             : Instance_Maps.Map;
         Own                   : Name_Sets.Set;
         Exports               : Export_Sets;
         Exports_All           : Boolean := True;
         Origins               : Key_Maps;
         Reexports             : Key_Maps;
         Linked                : Name_Sets.Set;
         Synonyms              : String_Maps.Map;
         Foreign_Exports       : Foreign_Export_Maps.Map;
         Has_Defaults          : Boolean := False;
         Defaults              : Default_Type_Vectors.Vector;
      end record;
      --  Defaults holds the types of this module's default declaration,
      --  if it Has_Defaults.
      --  Foreign_Exports holds this module's foreign exports and those of
      --  the modules it imports, by the name a host looks them up by.
      --  Origins maps a bare key an import inserted to the key its
      --  declaring module's importers hold it under, where they differ.
      --  Reexports maps each name the export list re-exports to the key
      --  this module holds it under (#168).
      --  Synonyms maps each name a type synonym may be written as here to
      --  the key the process's synonym table holds it under (#164).
      --  Linked holds the names whose tree in Values has been through
      --  Link_Name already (#166), so that it is renamed once rather than
      --  every time a handle links it.
      --  Own holds the names this module declares itself, as opposed to
      --  the ones it inherited through an Import. Only a module's own
      --  names are its to export, and only they are renamed when another
      --  module imports them, so the distinction has to be recorded as
      --  the declarations arrive -- the maps themselves cannot tell.

   overriding function Name (This : Instance) return String
   is (Leander.Names.To_String (This.Name));

   overriding function Imported (This : Instance) return Reference_Array;

   function Module_Prefix (Name : Leander.Names.Leander_Name) return String;
   --  The prefix a module puts on its own names when another module
   --  imports them: the module's name, the Prelude's included (#166).
   --  A hardcoded literal ("Y", "#add", "True") still works, because an
   --  importer holds every name under its bare key as well, and the
   --  machine links a name nobody declares exactly as written.

   function Is_Prefixable (Name : String) return Boolean;
   --  False for the names that must stay byte-identical wherever they
   --  appear: built-in syntax and the reserved operators, which the
   --  parser emits as literals; constructor operators, which are compiled
   --  where they are used; and synthetic names, which
   --  Skit.Compiler.Abstract_Variable matches by string.


   overriding procedure Import
     (This    : in out Instance;
      Env     : not null access Abstraction'Class;
      Mode    : Import_Visibility := All_Names;
      Types   : Leander.Names.Name_Array := [];
      Values  : Leander.Names.Name_Array := []);

   overriding procedure Bindings
     (This   : in out Instance;
      Groups : Leander.Core.Binding_Groups.Reference);

   overriding function Constructor
     (This : Instance;
      Name : Leander.Names.Leander_Name)
      return Leander.Core.Schemes.Reference;

   overriding function Constructor
     (This : Instance;
      Name : Leander.Names.Leander_Name)
      return Leander.Calculus.Tree;

   overriding function Con_Data_Type
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference;

   overriding function Data_Type
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference;

   overriding procedure Data_Type
     (This   : in out Instance;
      DT     : Leander.Data_Types.Reference);

   overriding function Label_Data_Type
     (This  : Instance;
      Label : String)
      return Leander.Data_Types.Reference;

   overriding procedure Type_Class
     (This  : in out Instance;
      Class : Leander.Core.Type_Classes.Reference);

   overriding procedure Type_Instance
     (This          : in out Instance;
      Class_Id      : Leander.Core.Conid;
      Constraints   : Leander.Core.Predicates.Predicate_Array;
      Instance_Type : Leander.Core.Types.Reference;
      Bindings      : Leander.Core.Binding_Groups.Reference);

   overriding function Exists
     (This  : Instance;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean;

   overriding function Reaches
     (This  : Instance;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean;

   function Linking_Import
     (This  : Instance'Class;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Reference;
   --  The first module This imports that reaches Name, for a lookup that
   --  This's own tables cannot answer.  Raises Constraint_Error, naming
   --  Name, when none does.

   overriding function Get_Class
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Core.Type_Classes.Reference;

   overriding function Get_Instances
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Core.Type_Instances.Reference_Array;

   overriding procedure Elaborate
     (This : in out Instance);

   overriding procedure Foreign_Import
     (This         : in out Instance;
      Name         : String;
      Foreign_Name : String;
      Signature    : Leander.Core.Types.Reference);

   overriding procedure Foreign_Export
     (This      : in out Instance;
      Name      : String;
      Binding   : String;
      Signature : Leander.Core.Types.Reference);

   overriding function Has_Foreign_Export
     (This : Instance;
      Name : String)
      return Boolean
   is (This.Foreign_Exports.Contains (Name));

   overriding function Foreign_Export_Binding
     (This : Instance;
      Name : String)
      return String
   is (Ada.Strings.Unbounded.To_String
         (This.Foreign_Exports.Element (Name).Binding));

   overriding function Foreign_Export_Type
     (This : Instance;
      Name : String)
      return Leander.Core.Types.Reference
   is (This.Foreign_Exports.Element (Name).Signature);

   overriding function Foreign_Export_Module
     (This : Instance;
      Name : String)
      return String
   is (Ada.Strings.Unbounded.To_String
         (This.Foreign_Exports.Element (Name).Module));

   overriding function Foreign_Export_Names
     (This : Instance)
      return Leander.Names.Name_Array;

   overriding procedure Set_Default_Types
     (This  : in out Instance;
      Types : Leander.Core.Types.Type_Array);

   overriding procedure Set_Scheme
     (This   : in out Instance;
      Name   : String;
      Scheme : Leander.Core.Schemes.Reference);

   overriding function Type_Env
     (This : Instance)
      return Leander.Core.Type_Env.Reference
   is (This.Type_Env);

   overriding function Variable_Binding_Exists
     (This : Instance;
      Name : String)
      return Boolean;

   overriding function Value_Names
     (This : Instance)
      return Leander.Names.Name_Array;

   overriding function Declares
     (This : Instance;
      Name : String)
      return Boolean
   is (This.Own.Contains (Name));

   overriding procedure Type_Synonym
     (This : in out Instance;
      Name : String);

   overriding function Synonym_Key
     (This : Instance;
      Name : String)
      return String
   is (if This.Synonyms.Contains (Name) then This.Synonyms.Element (Name)
       else "");

   overriding function Own_Synonyms
     (This : Instance)
      return Leander.Names.Name_Array;

   overriding function Canonical_Name
     (This : Instance;
      Name : String)
      return String
   is (if not Is_Prefixable (Name)
       then Name
       else Module_Prefix (This.Name) & "." & Name);

   overriding function Local_Name
     (This : Instance;
      Name : String)
      return String;

   overriding function Link_Name
     (This : Instance;
      Name : String)
      return String;

   overriding procedure Start_Exports (This : in out Instance);

   overriding function Exports_Everything (This : Instance) return Boolean
   is (This.Exports_All);

   overriding function Export_Names
     (This  : Instance;
      Space : Export_Space)
      return Leander.Names.Name_Array;

   overriding procedure Add_Export
     (This  : in out Instance;
      Name  : String;
      Space : Export_Space);

   overriding function Is_Exported
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return Boolean;

   overriding procedure Add_Reexport
     (This  : in out Instance;
      Name  : String;
      Key   : String;
      Space : Export_Space);

   overriding function Reexported_Names
     (This  : Instance;
      Space : Export_Space)
      return Leander.Names.Name_Array;

   overriding function Reexport_Key
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return String
   is (This.Reexports (Space).Element (Name));

   overriding function Holds
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return Boolean;

   overriding function Origin
     (This  : Instance;
      Key   : String;
      Space : Export_Space)
      return String;

   overriding function Export_Key
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return String;

   overriding function Declared_Names
     (This : Instance)
      return Leander.Names.Name_Array;

   overriding function Own_Classes
     (This : Instance)
      return Type_Class_Array;

   overriding function Own_Data_Types
     (This : Instance)
      return Data_Type_Array;

   overriding function Own_Instances
     (This : Instance)
      return Leander.Core.Type_Instances.Reference_Array;

   overriding function Get_Bound_Calculus
     (This : in out Instance;
      Name : String)
      return Leander.Calculus.Tree;

   Local_Boot_Env : Reference := null;

   procedure Error
     (Message : String);

   --------------
   -- Bindings --
   --------------

   overriding procedure Bindings
     (This   : in out Instance;
      Groups : Leander.Core.Binding_Groups.Reference)
   is
   begin
      This.Bindings := Groups;
      for V of Groups.Varids loop
         This.Own.Include (Core.To_String (V));
      end loop;
   end Bindings;

   --------------------
   -- Declared_Names --
   --------------------

   overriding function Declared_Names
     (This : Instance)
      return Leander.Names.Name_Array
   is
      Result : Leander.Names.Name_Array (1 .. Natural (This.Own.Length));
      Next   : Natural := 0;

      procedure Save (Item : String);

      ----------
      -- Save --
      ----------

      procedure Save (Item : String) is
      begin
         Next := Next + 1;
         Result (Next) := Leander.Names.To_Leander_Name (Item);
      end Save;

   begin
      for Name of This.Own loop
         Save (Name);
      end loop;
      return Result (1 .. Next);
   end Declared_Names;

   ------------------
   -- Own_Synonyms --
   ------------------

   overriding function Own_Synonyms
     (This : Instance)
      return Leander.Names.Name_Array
   is
      Result : Leander.Names.Name_Array
                 (1 .. Natural (This.Synonyms.Length));
      Next   : Natural := 0;
   begin
      for Position in This.Synonyms.Iterate loop
         declare
            Name : constant String := String_Maps.Key (Position);
         begin
            if This.Own.Contains (Name)
              and then String_Maps.Element (Position)
                         = This.Canonical_Name (Name)
            then
               Next := Next + 1;
               Result (Next) := Leander.Names.To_Leander_Name (Name);
            end if;
         end;
      end loop;
      return Result (1 .. Next);
   end Own_Synonyms;

   ------------------
   -- Type_Synonym --
   ------------------

   overriding procedure Type_Synonym
     (This : in out Instance;
      Name : String)
   is
   begin
      This.Synonyms.Include (Name, This.Canonical_Name (Name));
      This.Own.Include (Name);
   end Type_Synonym;

   --------------------
   -- Is_Prefixable --
   --------------------

   function Is_Prefixable (Name : String) return Boolean is
      subtype Symbol is Character
        with Static_Predicate =>
          Symbol in '!' | '#' | '$' | '%' | '&' | '*' | '+' | '.' | '/'
                  | '<' | '=' | '>' | '?' | '@' | '\' | '^' | '|' | '-'
                  | '~' | ':';
      --  The characters of an operator (Haskell 2010, section 2.4).
   begin
      if Name = "" then
         return False;
      end if;

      --  An operator a module declares is its own as much as a name is
      --  (#166).  Not the reserved operators, which are syntax, nor one
      --  that starts with a colon: a constructor operator, which is
      --  compiled where it is used rather than linked by name.
      if (for all Ch of Name => Ch in Symbol) then
         return Name (Name'First) /= ':'
           and then Name not in ".." | "=" | "\" | "|" | "<-" | "->"
                              | "@" | "~" | "=>";
      end if;

      if Name (Name'First) in '#' | '<' | '$' then
         return False;
      end if;

      if Name'Length >= 8
        and then Name (Name'First .. Name'First + 7) = "default:"
      then
         return False;
      end if;

      return (for some Ch of Name =>
                Ch in 'a' .. 'z' | 'A' .. 'Z' | '_');
   end Is_Prefixable;

   ----------------
   -- Add_Export --
   ----------------

   overriding procedure Add_Export
     (This  : in out Instance;
      Name  : String;
      Space : Export_Space)
   is
   begin
      This.Exports (Space).Include (Name);
   end Add_Export;

   ------------------
   -- Export_Names --
   ------------------

   overriding function Export_Names
     (This  : Instance;
      Space : Export_Space)
      return Leander.Names.Name_Array
   is
      Result : Leander.Names.Name_Array
                 (1 .. Natural (This.Exports (Space).Length));
      Next   : Natural := 0;

      procedure Save (Item : String);

      ----------
      -- Save --
      ----------

      procedure Save (Item : String) is
      begin
         Next := Next + 1;
         Result (Next) := Leander.Names.To_Leander_Name (Item);
      end Save;

   begin
      for Name of This.Exports (Space) loop
         Save (Name);
      end loop;
      return Result (1 .. Next);
   end Export_Names;

   -----------------
   -- Is_Exported --
   -----------------

   overriding function Is_Exported
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return Boolean
   is
   begin
      if Name = "" then
         return False;
      elsif Name (Name'First) = '#' then
         --  A Skit primitive is an FFI symbol, not a Haskell entity, and
         --  is private to the module that imported it however that
         --  module's export list reads.
         return False;
      elsif not Is_Prefixable (Name) then
         --  Built-in syntax -- [] : () (,) -> -- and the synthetic names
         --  dictionary passing matches by string. Every list or tuple
         --  literal is an ECon on one of these, so they are in scope
         --  everywhere and no export list mentions them. Real Haskell's
         --  Prelude does not list them either, for the same reason.
         return True;
      elsif This.Exports_All then
         return This.Own.Contains (Name);
      else
         return This.Exports (Space).Contains (Name);
      end if;
   end Is_Exported;

   ------------------
   -- Add_Reexport --
   ------------------

   overriding procedure Add_Reexport
     (This  : in out Instance;
      Name  : String;
      Key   : String;
      Space : Export_Space)
   is
   begin
      This.Exports (Space).Include (Name);
      This.Reexports (Space).Include (Name, Key);
   end Add_Reexport;

   ----------------------
   -- Reexported_Names --
   ----------------------

   overriding function Reexported_Names
     (This  : Instance;
      Space : Export_Space)
      return Leander.Names.Name_Array
   is
      Result : Leander.Names.Name_Array
                 (1 .. Natural (This.Reexports (Space).Length));
      Count  : Natural := 0;
   begin
      for Position in This.Reexports (Space).Iterate loop
         Count := Count + 1;
         Result (Count) :=
           Leander.Names.To_Leander_Name (String_Maps.Key (Position));
      end loop;
      return Result;
   end Reexported_Names;

   ----------------
   -- Export_Key --
   ----------------

   overriding function Export_Key
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return String
   is
   begin
      if not This.Own.Contains (Name)
        and then This.Reexports (Space).Contains (Name)
      then
         return This.Origin (This.Reexports (Space).Element (Name), Space);
      else
         return This.Canonical_Name (Name);
      end if;
   end Export_Key;

   -----------
   -- Holds --
   -----------

   overriding function Holds
     (This  : Instance;
      Name  : String;
      Space : Export_Space)
      return Boolean
   is
   begin
      case Space is
         when Type_Names =>
            return This.Tycons.Contains (Name)
              or else This.Synonyms.Contains (Name)
              or else This.Classes.Contains (Name);
         when Value_Names =>
            return This.Cons.Contains (Name)
              or else This.Type_Env.Contains
                        (Leander.Names.To_Leander_Name (Name));
      end case;
   end Holds;

   ------------
   -- Origin --
   ------------

   overriding function Origin
     (This  : Instance;
      Key   : String;
      Space : Export_Space)
      return String
   is
   begin
      if This.Own.Contains (Key) then
         return This.Canonical_Name (Key);
      elsif This.Origins (Space).Contains (Key) then
         return This.Origins (Space).Element (Key);
      else
         return Key;
      end if;
   end Origin;

   --------------------
   -- Start_Exports --
   --------------------

   overriding procedure Start_Exports (This : in out Instance) is
   begin
      This.Exports_All := False;
   end Start_Exports;

   ----------------
   -- Local_Name --
   ----------------

   overriding function Local_Name
     (This : Instance;
      Name : String)
      return String
   is
      Prefix : constant String := Module_Prefix (This.Name);
   begin
      if Prefix /= ""
        and then Name'Length > Prefix'Length + 1
        and then Name (Name'First .. Name'First + Prefix'Length) = Prefix & "."
      then
         return Name (Name'First + Prefix'Length + 1 .. Name'Last);
      else
         return Name;
      end if;
   end Local_Name;

   ---------------
   -- Link_Name --
   ---------------

   overriding function Link_Name
     (This : Instance;
      Name : String)
      return String
   is
   begin
      if not Is_Prefixable (Name) then
         return Name;
      elsif This.Own.Contains (Name) then
         return This.Canonical_Name (Name);
      elsif This.Origins (Value_Names).Contains (Name) then
         return This.Origins (Value_Names).Element (Name);
      else
         return Name;
      end if;
   end Link_Name;

   -------------------
   -- Module_Prefix --
   -------------------

   function Module_Prefix (Name : Leander.Names.Leander_Name) return String
   is (Leander.Names.To_String (Name));

   ----------------------
   -- Boot_Environment --
   ----------------------

   function Boot_Environment return Reference is
   begin
      if Local_Boot_Env = null then
         Local_Boot_Env := Prelude.Create;
      end if;
      return Local_Boot_Env;
   end Boot_Environment;

   -----------------
   -- Constructor --
   -----------------

   overriding function Constructor
     (This : Instance;
      Name : Leander.Names.Leander_Name)
      return Leander.Core.Schemes.Reference
   is
      Key : constant String := Leander.Names.To_String (Name);
   begin
      if This.Cons.Contains (Key) then
         return This.Cons.Element (Key).Scheme;
      end if;
      return Linking_Import (This, Name, Constructor).Constructor (Name);
   end Constructor;

   -----------------
   -- Constructor --
   -----------------

   overriding function Constructor
     (This : Instance;
      Name : Leander.Names.Leander_Name)
      return Leander.Calculus.Tree
   is
      Key : constant String := Leander.Names.To_String (Name);
   begin
      if This.Cons.Contains (Key) then
         return This.Cons.Element (Key).Defn;
      end if;
      return Linking_Import (This, Name, Constructor).Constructor (Name);
   end Constructor;

   -------------------
   -- Con_Data_Type --
   -------------------

   overriding function Con_Data_Type
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference
   is
      Key : constant String := Core.To_String (Id);
   begin
      if This.Cons.Contains (Key) then
         return This.Cons.Element (Key).DT;
      end if;
      return Linking_Import
        (This, Leander.Names.Leander_Name (Id), Constructor)
          .Con_Data_Type (Id);
   end Con_Data_Type;

   ---------------
   -- Data_Type --
   ---------------

   overriding function Data_Type
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Data_Types.Reference
   is
      Key : constant String := Core.To_String (Id);
   begin
      if This.Tycons.Contains (Key) then
         return This.Tycons.Element (Key);
      end if;
      return Linking_Import
        (This, Leander.Names.Leander_Name (Id), Type_Constructor)
          .Data_Type (Id);
   end Data_Type;

   -----------------------------
   -- Variable_Binding_Exists --
   -----------------------------

   overriding function Variable_Binding_Exists
     (This : Instance;
      Name : String)
      return Boolean
   is
      use type Leander.Core.Bindings.Reference;
      use type Leander.Core.Binding_Groups.Reference;
      L : constant Leander.Names.Leander_Name :=
            Leander.Names.To_Leander_Name (This.Local_Name (Name));
   begin
      --  A module built from its .skix image has no binding
      --  group at all, so the null check is not merely defensive here.
      return This.Values.Contains (L)
        or else (This.Bindings /= null
                 and then This.Bindings.Lookup (L) /= null)
        or else (for some Import of This.Imports =>
                   Import.Variable_Binding_Exists (Import.Local_Name (Name)));
   end Variable_Binding_Exists;

   -----------------
   -- Value_Names --
   -----------------

   overriding function Value_Names
     (This : Instance)
      return Leander.Names.Name_Array
   is
      use type Leander.Core.Binding_Groups.Reference;
      use type Leander.Names.Name_Array;
   begin
      --  This.Values starts out holding only what's been eagerly inserted
      --  (foreign imports -- see Foreign_Import below) or already lazily
      --  forced via Get_Bound_Calculus; ordinary top-level bindings are
      --  compiled into it on first Get_Bound_Calculus call. This.Bindings
      --  is the static declared set, so the union of both is every
      --  top-level name regardless of whether it's been forced yet.
      if This.Bindings = null then
         return This.Values.Get_Keys;
      else
         declare
            Declared : constant Leander.Names.Name_Array :=
              [for V of This.Bindings.Varids => Leander.Names.Leander_Name (V)];
            Forced   : constant Leander.Names.Name_Array :=
                         This.Values.Get_Keys;
            Union    : constant Leander.Names.Name_Array :=
                         Declared & Forced;
            Seen     : Name_Sets.Set;
            Result   : Leander.Names.Name_Array
                         (1 .. Declared'Length + Forced'Length);
            Count    : Natural := 0;
         begin
            --  Forcing a binding compiles it into Values while it stays in
            --  Bindings, so the two overlap as soon as anything has been
            --  evaluated. Dump_Module turns this list into an image's
            --  export set, and an export named twice is at best wasted.
            for N of Union loop
               if not Seen.Contains (Leander.Names.To_String (N)) then
                  Seen.Include (Leander.Names.To_String (N));
                  Count := Count + 1;
                  Result (Count) := N;
               end if;
            end loop;
            return Result (1 .. Count);
         end;
      end if;
   end Value_Names;

   -----------------
   -- Own_Classes --
   -----------------

   overriding function Own_Classes
     (This : Instance)
      return Type_Class_Array
   is
      Count : Natural := 0;
   begin
      for Position in This.Classes.Iterate loop
         Count := Count + 1;
      end loop;

      return R : Type_Class_Array (1 .. Count) do
         declare
            J : Positive := 1;
         begin
            for Position in This.Classes.Iterate loop
               R (J) := Type_Class_Maps.Element (Position);
               J := J + 1;
            end loop;
         end;
      end return;
   end Own_Classes;

   --------------------
   -- Own_Data_Types --
   --------------------

   overriding function Own_Data_Types
     (This : Instance)
      return Data_Type_Array
   is
      Count : Natural := 0;
   begin
      for Position in This.Tycons.Iterate loop
         Count := Count + 1;
      end loop;

      return R : Data_Type_Array (1 .. Count) do
         declare
            J : Positive := 1;
         begin
            for Position in This.Tycons.Iterate loop
               R (J) := Tycon_Maps.Element (Position);
               J := J + 1;
            end loop;
         end;
      end return;
   end Own_Data_Types;

   -------------------
   -- Own_Instances --
   -------------------

   overriding function Own_Instances
     (This : Instance)
      return Leander.Core.Type_Instances.Reference_Array
   is
      Keys  : constant Leander.Names.Name_Array := This.Instances.Get_Keys;
      Count : Natural := 0;
   begin
      for Key of Keys loop
         Count := Count + Natural (This.Instances.Element (Key).Length);
      end loop;

      return R : Leander.Core.Type_Instances.Reference_Array (1 .. Count) do
         declare
            J : Positive := 1;
         begin
            for Key of Keys loop
               for Rec of This.Instances.Element (Key) loop
                  R (J) := Rec.Element;
                  J := J + 1;
               end loop;
            end loop;
         end;
      end return;
   end Own_Instances;

   ---------------
   -- Data_Type --
   ---------------

   overriding procedure Data_Type
     (This   : in out Instance;
      DT     : Leander.Data_Types.Reference)
   is
   begin
      This.Tycons.Insert (Core.To_String (DT.Id), DT);
      This.Own.Include (Core.To_String (DT.Id));
      for I in 1 .. DT.Constructor_Count loop
         declare
            Id : constant Leander.Core.Conid :=
                   DT.Constructor_Name (I);
         begin
            This.Values.Insert
              (Leander.Names.Leander_Name (Id), DT.Constructor_Calculus (I));
            This.Cons.Insert
              (Core.To_String (Id),
               Con_Record'
                 (DT.Constructor_Type (I),
                  DT.Constructor_Calculus (I),
                  DT));
            This.Own.Include (Core.To_String (Id));
            This.Type_Env :=
              This.Type_Env.Compose
                (Core.Varid (Id),
                 DT.Constructor_Type (I));
         end;
      end loop;
   end Data_Type;

   ---------------
   -- Elaborate --
   ---------------

   overriding procedure Elaborate
     (This : in out Instance)
   is
      Context : Leander.Core.Inference.Inference_Context :=
                  Leander.Core.Inference.Initial_Context (This.Type_Env);

      procedure Elaborate_Instance
        (Class : Leander.Core.Type_Classes.Reference;
         Inst  : Instance_Record);

      procedure Set_Defaulting
        (To : in out Leander.Core.Inference.Inference_Context);
      --  Default To's ambiguous types as this module says.

      ------------------------
      -- Elaborate_Instance --
      ------------------------

      procedure Elaborate_Instance
        (Class : Leander.Core.Type_Classes.Reference;
         Inst  : Instance_Record)
      is
         Methods        : constant Core.Varid_Array := Class.Methods;
         Internal_Names : Core.Varid_Array (Methods'Range) :=
                            [others => Methods (Methods'First)];
      begin
         for I in Methods'Range loop
            Internal_Names (I) := Core.Varid (Leander.Names.New_Name);
         end loop;

         declare
                     Inst_Context : Leander.Core.Inference.Inference_Context :=
                                      Leander.Core.Inference.Initial_Context
                                        (This.Type_Env);
                     Inst_Type    : constant Leander.Core.Types.Reference :=
                                      Inst.Element.Predicate.Get_Type;
                     New_Bindings : Leander.Core.Binding_Groups.Reference;

                     function Method_Dictionaries
                       (Id      : Core.Varid;
                        Binding : Leander.Core.Bindings.Reference;
                        Calc    : Leander.Calculus.Tree)
                        return Leander.Calculus.Tree;

                     -------------------------
                     -- Method_Dictionaries --
                     -------------------------

                     function Method_Dictionaries
                       (Id      : Core.Varid;
                        Binding : Leander.Core.Bindings.Reference;
                        Calc    : Leander.Calculus.Tree)
                        return Leander.Calculus.Tree
                     is
                        use type Leander.Core.Bindings.Reference;

                        --  The scheme the method's binding was given, as
                        --  below: the class's, or its default's.
                        Scheme : constant Leander.Core.Schemes.Reference :=
                          (if Inst.Bindings.Lookup
                             (Leander.Names.Leander_Name (Id)) /= null
                           then Class.Method_Scheme (Id)
                           else This.Type_Env.Element
                             (Leander.Names.To_Leander_Name
                                ("default:"
                                 & Core.To_String (Class.Id)
                                 & ":" & Core.To_String (Id))));
                        Gs     : constant
                          Leander.Core.Predicates.Predicate_Array :=
                            Scheme.Fresh_Instance.Predicates;
                        Ds     : constant
                          Leander.Core.Predicates.Predicate_Array :=
                            Binding.Dictionaries;

                        --  The binding's dictionaries are the instance's
                        --  context, then the scheme's.
                        Offset : constant Integer := Ds'Length - Gs'Length;
                        Own    : Leander.Core.Predicates.Predicate_Array
                          (1 .. Gs'Length);
                        Count  : Natural := 0;
                        Result : Leander.Calculus.Tree := Calc;

                        function Class_Vars
                          (From : Positive)
                           return Leander.Core.Tyvars.Tyvar_Array
                        is (if From > Gs'Last then [1 .. 0 => <>]
                            elsif Gs (From).Class_Name
                              = Core.To_String (Class.Id)
                            then Gs (From).Get_Type.Get_Tyvars
                            else Class_Vars (From + 1));
                        --  The type variables of the class's predicate,
                        --  the first of its class in the scheme.

                        Class_Tyvars : constant
                          Leander.Core.Tyvars.Tyvar_Array :=
                            Class_Vars (Gs'First);
                     begin
                        --  A method's own context -- Num b, in
                        --  conv :: Num b => a -> b -- is the part of the
                        --  scheme that does not mention the class's type
                        --  variable.  A use site applies those dictionaries
                        --  to the method it selects, after the class's, in
                        --  the method's declared order, so the method takes
                        --  them as parameters (issue #247).  Left free,
                        --  they would be taken by the dictionary itself,
                        --  below.
                        for I in Gs'Range loop
                           declare
                              Vs : constant Leander.Core.Tyvars.Tyvar_Array
                                := Gs (I).Get_Type.Get_Tyvars;
                           begin
                              if Vs'Length > 0
                                and then Leander.Core.Tyvars.Intersection
                                  (Vs, Class_Tyvars)'Length = 0
                              then
                                 declare
                                    P : constant
                                      Leander.Core.Predicates.Instance :=
                                        Ds (Ds'First + Offset
                                            + I - Gs'First);
                                 begin
                                    Count := Count + 1;
                                    Own (Count) :=
                                      Leander.Core.Predicates.Predicate
                                        (P.Class_Id,
                                         Leander.Core.Types.Reference
                                           (P.Get_Type.Apply
                                              (Inst_Context
                                                 .Current_Substitution)));
                                 end;
                              end if;
                           end;
                        end loop;

                        Result := Leander.Core.Expressions.Supply_Superclasses
                          (Result, Own (1 .. Count), Inst_Context,
                           This'Unchecked_Access);
                        for Q of reverse Own (1 .. Count) loop
                           Result := Leander.Calculus.Lambda
                             ("<" & Q.Show & ">", Result);
                        end loop;
                        return Result;
                     end Method_Dictionaries;

                  begin
                     --  Build a new binding group where each method is
                     --  an EXPLICIT binding with a scheme specific to
                     --  this instance, derived from the class method
                     --  scheme by substituting the class type variable
                     --  with the instance type. Making instance methods
                     --  explicit (rather than implicit) ensures that
                     --  cross-method calls within the instance body
                     --  (e.g. min's use of <=) see the right predicate
                     --  (e.g. Ord Int) and compile to a dictionary
                     --  application.
                     declare
                        Explicit_Array :
                          Leander.Core.Bindings.Reference_Array
                            (1 .. Methods'Length);
                        Explicit_Count : Natural := 0;
                        Builder        :
                          Leander.Core.Binding_Groups.Instance_Builder;
                     begin
                        for Idx in Methods'Range loop
                           declare
                              use type Leander.Core.Bindings.Reference;
                              Id            : constant Core.Varid :=
                                                Methods (Idx);
                              Internal_Id   : constant Core.Varid :=
                                                Internal_Names (Idx);
                              B             : constant
                                Leander.Core.Bindings.Reference :=
                                  Inst.Bindings.Lookup
                                    (Leander.Names.Leander_Name (Id));
                              --  A missing method's synthetic body just
                              --  calls the class's precompiled generic
                              --  default (Type_Class), so its OWN scheme
                              --  -- not the method's published signature
                              --  -- is what determines which dictionaries
                              --  need substituting here: a default's body
                              --  can genuinely need a superclass dictionary
                              --  (e.g. Ord's "compare" default calls Eq's
                              --  "==") that the method's own public
                              --  signature never mentions, since Haskell
                              --  method signatures don't restate
                              --  superclass constraints -- a real, provided
                              --  method never has this gap because its
                              --  body compiles against a concrete instance
                              --  type from the start, resolving any
                              --  superclass reference directly via
                              --  instance search, no parameter needed.
                              Global_Scheme : constant
                                Leander.Core.Schemes.Reference :=
                                  (if B /= null
                                   then Class.Method_Scheme (Id)
                                   else This.Type_Env.Element
                                     (Leander.Names.To_Leander_Name
                                        ("default:"
                                         & Core.To_String (Class.Id)
                                         & ":" & Core.To_String (Id))));
                              Global_QT     : constant
                                Leander.Core.Qualified_Types.Reference :=
                                  Global_Scheme.Fresh_Instance;
                           begin
                              if B /= null or else Class.Has_Default (Id)
                              then
                                 declare
                                    --  A method the instance omits, but
                                    --  which the class has a default for
                                    --  (Type_Class already compiled that
                                    --  default once, generically, under
                                    --  this synthetic name), falls back to
                                    --  a synthetic one-equation, point-free
                                    --  binding that just calls it. Compiled
                                    --  through the exact same
                                    --  Match/Subst/Quantify pipeline as a
                                    --  real B below, the reference resolves
                                    --  to this instance's own dictionary
                                    --  via ordinary Dict_Expr instance
                                    --  search, exactly as any other
                                    --  cross-method call would.
                                    Alts : constant
                                      Leander.Core.Alts.Reference_Array :=
                                        (if B /= null
                                         then B.Alts
                                         else
                                           [Leander.Core.Alts.Alt
                                              (Leander.Core.Expressions
                                                 .Variable
                                                   (Leander.Source
                                                      .No_Location,
                                                    Core.To_Varid
                                                      ("default:"
                                                       & Core.To_String
                                                         (Class.Id)
                                                       & ":"
                                                       & Core.To_String
                                                         (Id))))]);
                                 begin
                                 for P of Global_QT.Predicates loop
                                    if P.Class_Name
                                      = Core.To_String (Class.Id)
                                    then
                                       declare
                                          Success : Boolean;
                                          Subst   : constant
                                            Leander.Core.Substitutions
                                              .Instance :=
                                                Leander.Core.Types.Match
                                                  (P.Get_Type, Inst_Type,
                                                   Success);
                                       begin
                                          if Success then
                                             declare
                                                use type Leander.Core
                                                  .Predicates.Predicate_Array;
                                                Method_QT : constant
                                                  Leander.Core.Qualified_Types
                                                    .Reference :=
                                                    Leander.Core
                                                      .Qualified_Types
                                                        .Reference
                                                          (Global_QT.Apply
                                                             (Subst));

                                                --  The instance's own context
                                                --  comes first, in declared
                                                --  order.  Inference then
                                                --  records it as the method's
                                                --  first dictionaries, in this
                                                --  method's own type
                                                --  variables, which is how
                                                --  the context is matched up
                                                --  with what the body raises
                                                --  (see Case B below).
                                                Inst_QT : constant
                                                  Leander.Core.Qualified_Types
                                                    .Reference :=
                                                    Leander.Core
                                                      .Qualified_Types
                                                        .Qualified_Type
                                                          (Inst.Element
                                                             .Qualifier
                                                             .Predicates
                                                           & Method_QT
                                                             .Predicates,
                                                           Method_QT
                                                             .Get_Type);
                                                Inst_Scheme : constant
                                                  Leander.Core.Schemes
                                                    .Reference :=
                                                    Leander.Core.Schemes
                                                      .Quantify
                                                        (Inst_QT.all
                                                           .Get_Tyvars,
                                                         Inst_QT);
                                             begin
                                                Explicit_Count :=
                                                  Explicit_Count + 1;
                                                Explicit_Array
                                                  (Explicit_Count) :=
                                                    Leander.Core.Bindings
                                                      .Explicit_Binding
                                                        (Internal_Id,
                                                         Alts,
                                                         Inst_Scheme);
                                             end;
                                          end if;
                                       end;
                                       exit;
                                    end if;
                                 end loop;
                                 end;
                              end if;
                           end;
                        end loop;

                        if Explicit_Count > 0 then
                           Builder.Add_Explicit_Bindings
                             (Explicit_Array (1 .. Explicit_Count));
                        end if;
                        New_Bindings := Builder.Get_Binding_Group;
                     end;

                     Set_Defaulting (Inst_Context);
                     Leander.Core.Binding_Groups.Inference.Infer
                       (Inst_Context, New_Bindings);

                     --  Existing: for concrete instances, unify stray
                     --  class predicates with the concrete type.
                     if Inst_Type.Get_Tyvars'Length = 0 then
                        for P of Inst_Context.Current_Predicates loop
                           if P.Class_Name
                             = Inst.Element.Predicate.Class_Name
                             and then P.Get_Type.Get_Tyvars'Length > 0
                           then
                              Leander.Core.Types.Unification.Unify
                                (Inst_Context, P.Get_Type, Inst_Type);
                           end if;
                        end loop;
                     end if;

                     --  Change 2: for constrained instances, unify the
                     --  collected predicates so all element-type variables
                     --  converge to the qualifier's type variable, and all
                     --  recursive-instance predicates converge to Inst_Type.
                     if Inst_Type.Get_Tyvars'Length > 0 then
                        --  Case A: same-class, non-HNF predicates that
                        --  structurally match Inst_Type → unify with Inst_Type.
                        for P of Inst_Context.Current_Predicates loop
                           if P.Class_Name
                             = Inst.Element.Predicate.Class_Name
                             and then not P.Get_Type.all.Head_Normal_Form
                             and then not Leander.Core.Types.Equivalent
                               (P.Get_Type, Inst_Type)
                             and then P.Get_Type.all.Get_Tyvars'Length > 0
                           then
                              declare
                                 Success : Boolean;
                                 S       : constant
                                   Leander.Core.Substitutions.Instance :=
                                     Leander.Core.Types.Match
                                       (P.Get_Type, Inst_Type, Success);
                              begin
                                 pragma Unreferenced (S);
                                 if Success then
                                    Leander.Core.Types.Unification.Unify
                                      (Inst_Context, P.Get_Type, Inst_Type);
                                 end if;
                              end;
                           end if;
                        end loop;
                        --  Case B: each method was inferred with the
                        --  instance's context as its first dictionaries,
                        --  in its own fresh type variables.  Unify them,
                        --  position by position, with the context itself,
                        --  so that every method names the same dictionary
                        --  parameters.  Matching by class instead would
                        --  merge the variables of a context such as
                        --  (Eq a, Eq b).
                        declare
                           Qs : constant
                             Leander.Core.Predicates.Predicate_Array :=
                               Inst.Element.Qualifier.Predicates;
                        begin
                           for Idx in Methods'Range loop
                              declare
                                 use type Leander.Core.Bindings.Reference;
                                 B : constant
                                   Leander.Core.Bindings.Reference :=
                                     New_Bindings.Lookup
                                       (Leander.Names.Leander_Name
                                          (Internal_Names (Idx)));
                              begin
                                 if B /= null
                                   and then B.Dictionaries'Length >= Qs'Length
                                 then
                                    declare
                                       Ds : constant
                                         Leander.Core.Predicates
                                           .Predicate_Array :=
                                             B.Dictionaries;
                                    begin
                                       for I in Qs'Range loop
                                          Leander.Core.Types.Unification.Unify
                                            (Inst_Context,
                                             Ds (Ds'First + I - Qs'First)
                                               .Get_Type,
                                             Qs (I).Get_Type);
                                       end loop;
                                    end;
                                 end if;
                              end;
                           end loop;
                        end;
                     end if;

                     for Idx in Methods'Range loop
                        declare
                           use type Leander.Core.Bindings.Reference;
                           B : constant Leander.Core.Bindings.Reference :=
                                 New_Bindings.Lookup
                                   (Leander.Names.Leander_Name
                                      (Internal_Names (Idx)));
                        begin
                           if B /= null then
                              B.Update_Type (Inst_Context);
                           end if;
                        end;
                     end loop;

                     declare
                        D : Leander.Calculus.Tree :=
                              Leander.Calculus.Symbol ("$class");
                     begin
                        for Idx in Methods'Range loop
                           declare
                              use type Leander.Core.Bindings.Reference;
                              Id      : constant Core.Varid := Methods (Idx);
                              Binding : constant Leander.Core.Bindings.Reference
                                := New_Bindings.Lookup
                                  (Leander.Names.Leander_Name
                                     (Internal_Names (Idx)));
                           begin
                              if Binding = null then
                                 Error
                                   ("In instance "
                                    & Inst.Element.Predicate.Show
                                    & ": "
                                    & "no class method "
                                    & Leander.Names.To_String
                                      (Leander.Names.Leander_Name (Id))
                                    & " found");
                              else
                                 --  With the rename above, the binding is
                                 --  under an internal name and references
                                 --  to the method name (e.g. "==") inside
                                 --  the body resolve to the class method
                                 --  polymorphically. Self-referential uses
                                 --  keep their Eq<T> predicate, which
                                 --  compiles to a <Eq T> dict reference;
                                 --  the environment-level Y wrap below
                                 --  ties the dictionary knot.
                                 declare
                                    Calc : constant Leander.Calculus.Tree :=
                                      Binding.To_Calculus
                                        (Inst_Context, This'Unchecked_Access);
                                 begin
                                    D :=
                                      Leander.Calculus.Apply
                                        (D,
                                         Method_Dictionaries
                                           (Id, Binding, Calc));
                                 end;
                              end if;
                           end;
                        end loop;

                        --  Then the dictionary of each direct superclass at
                        --  the instance type, found like any other: Ord Int
                        --  carries Eq Int (issue #129).  A superclass with
                        --  no instance makes this instance an error, as in
                        --  Haskell, rather than a failure at link time.
                        declare
                           Context_Ps : constant
                             Leander.Core.Predicates.Predicate_Array :=
                               Inst.Element.Qualifier.Predicates;
                           At_Type    : constant Leander.Core.Types.Reference
                             := Leander.Core.Types.Reference
                                  (Inst_Type.Apply
                                     (Inst_Context.Current_Substitution));
                        begin
                           for Super of Class.Super_Classes loop
                              declare
                                 P : constant
                                   Leander.Core.Predicates.Instance :=
                                     Leander.Core.Predicates.Predicate
                                       (Super, At_Type);
                                 Found : Boolean := True;
                              begin
                                 if not P.Get_Type.all.Head_Normal_Form then
                                    declare
                                       Ps : constant
                                         Leander.Core.Predicates
                                           .Predicate_Array :=
                                             This.By_Instance (P, Found);
                                    begin
                                       pragma Unreferenced (Ps);
                                    end;
                                 elsif not This.Entails (Context_Ps, P) then
                                    Found := False;
                                 end if;

                                 if not Found then
                                    Error
                                      ("instance "
                                       & Inst.Element.Predicate.Show
                                       & ": no instance for " & P.Show
                                       & ", which is a superclass of "
                                       & Core.To_String (Class.Id));
                                    Leander.Errors.Note_Error;
                                 end if;

                                 D := Leander.Calculus.Apply
                                   (D,
                                    Leander.Core.Expressions.Dictionary
                                      (This'Unchecked_Access, P));
                              end;
                           end loop;
                        end;

                        D := Leander.Calculus.Lambda ("$class", D);
                        declare
                           Dict_Name : constant String :=
                             "<" & Inst.Element.Predicate.Show & ">";
                           All_Ps    : constant
                             Leander.Core.Predicates.Predicate_Array :=
                               Inst_Context.Current_Predicates;
                           Context_Ps : constant
                             Leander.Core.Predicates.Predicate_Array :=
                               Inst.Element.Qualifier.Predicates;

                           --  A use site applies one dictionary per
                           --  context predicate, in declared order (see
                           --  Dict_Expr), so those are the parameters,
                           --  outermost first.
                           Qs        : constant
                             Leander.Core.Predicates.Predicate_Array
                               (1 .. Context_Ps'Length) :=
                               [for I in 1 .. Context_Ps'Length =>
                                  Leander.Core.Predicates.Predicate
                                    (Context_Ps (Context_Ps'First + I - 1)
                                       .Class_Id,
                                     Leander.Core.Types.Reference
                                       (Context_Ps (Context_Ps'First + I - 1)
                                          .Get_Type.Apply
                                            (Inst_Context
                                               .Current_Substitution)))];

                        begin
                           --  A superclass of a context predicate -- Eq a,
                           --  for an instance whose context is Ord a -- is
                           --  selected from that predicate's dictionary,
                           --  not passed separately.
                           D := Leander.Core.Expressions.Supply_Superclasses
                             (D, Qs, Inst_Context, This'Unchecked_Access);

                           for P of reverse All_Ps loop
                              declare
                                 Dict_P : constant String :=
                                   "<" & P.Show & ">";
                              begin
                                 --  Change 3: skip the instance-type
                                 --  predicate itself; it is handled by Y.
                                 if P.Get_Type.all.Get_Tyvars'Length > 0
                                   and then not Leander.Core.Types.Equivalent
                                     (P.Get_Type, Inst_Type)
                                   and then
                                     (for all Q of Qs =>
                                        "<" & Q.Show & ">" /= Dict_P)
                                   and then
                                     Leander.Calculus.Has_Reference
                                       (D, Dict_P)
                                 then
                                    D := Leander.Calculus.Lambda
                                      (Dict_P, D);
                                 end if;
                              end;
                           end loop;

                           for Q of reverse Qs loop
                              D := Leander.Calculus.Lambda
                                ("<" & Q.Show & ">", D);
                           end loop;
                           if Leander.Calculus.Has_Reference
                             (D, Dict_Name)
                           then
                              D := Leander.Calculus.Apply
                                (Leander.Calculus.Symbol ("Y"),
                                 Leander.Calculus.Lambda (Dict_Name, D));
                           end if;
                           This.Values.Insert
                             (Leander.Names.To_Leander_Name (Dict_Name), D);
                        end;
                     end;
                  end;
      end Elaborate_Instance;

      --------------------
      -- Set_Defaulting --
      --------------------

      procedure Set_Defaulting
        (To : in out Leander.Core.Inference.Inference_Context)
      is
         Types : Leander.Core.Types.Type_Array
           (1 .. Natural (This.Defaults.Length)) :=
             [others => Leander.Core.Types.T_Int];
      begin
         To.Set_Defaulting_Classes (This'Unchecked_Access);
         if This.Has_Defaults then
            for I in Types'Range loop
               Types (I) :=
                 Leander.Core.Types.Reference (This.Defaults.Element (I));
            end loop;
            To.Set_Default_Types (Types);
         end if;
      end Set_Defaulting;

   begin
      Set_Defaulting (Context);
      --  So that an explicit binding's body is checked against its
      --  declared context.
      Context.Set_Class_Environment (This'Unchecked_Access);

      Leander.Core.Binding_Groups.Inference.Infer
        (Context, This.Bindings);

      This.Context := Context;
      This.Type_Env :=
        Context.Type_Env.Save (This.Type_Env, Context.Current_Substitution);

      if Context.OK then
         declare
            Ids : constant Core.Varid_Array := This.Bindings.Varids;
         begin
            for Id of Ids loop
               This.Bindings.Lookup (Leander.Names.Leander_Name (Id))
                 .Update_Type (Context);
            end loop;
         end;
      else
         --  Inference_Context.Error has already reported whatever went
         --  wrong; without this the module would go on to report itself
         --  loaded regardless.
         Leander.Errors.Note_Error;
      end if;

      --  Compile each class's own default method implementations (if it
      --  provides any) once, generically -- parameterized by whatever
      --  dictionaries they need, never substituting the class's own type
      --  variable for a concrete type. Dict_Expr
      --  (leander-core-expressions.adb) short-circuits to a bare, free
      --  dictionary symbol for any predicate still headed by a type
      --  variable, with no instance search -- so leaving the class tyvar
      --  abstract throughout is exactly what lets a same-class (or
      --  superclass) method reference compile to a plain "<ClassName tv>"
      --  placeholder instead of needing a concrete instance right now.
      --  Elaborate_Instance's fallback (below) supplies that placeholder
      --  with the real, current instance's own dictionary via ordinary
      --  instance substitution -- the same mechanism a hand-written
      --  default body already goes through -- so this needs no new
      --  Calculus machinery. Stored as an ordinary value under a synthetic
      --  name, so it travels through a .skix image exactly like any other
      --  compiled value (see issue #65) with no changes needed to
      --  Dump_Module or Leander.Images.
      --
      --  This must run here, not at Type_Class/parse time: a default body
      --  can reference ordinary top-level bindings (e.g. Eq's "/=" default
      --  calling "not"), whose schemes only exist in This.Type_Env once the
      --  Infer call above has run.
      --
      --  Only for the classes this module declares (issue #122).  An
      --  imported class's defaults were compiled by the module that
      --  declares it, in that module's scope, and are reached from here
      --  by linkage like any other binding: their schemes arrive with the
      --  import, and a "default:" name is never prefixed.  Compiling them
      --  again here would see only what that module exports, and an
      --  imported class sits in This.Classes under two keys, so it would
      --  be compiled twice under one name.
      for Position in This.Classes.Iterate loop
         declare
            Class   : constant Leander.Core.Type_Classes.Reference :=
                        Type_Class_Maps.Element (Position);
            Key     : constant String := Type_Class_Maps.Key (Position);
            Own     : constant Boolean :=
                        Key = Core.To_String (Class.Id)
                        and then This.Own.Contains (Key);
            Methods : constant Core.Varid_Array := Class.Methods;
         begin
            for I in Methods'Range loop
               if Own
                 and then Class.Has_Default (Methods (I))
                 and then Class.Bindings.Lookup
                   (Leander.Names.Leander_Name (Methods (I))).Alts'Length > 0
               then
                  declare
                     Method_Context : Leander.Core.Inference.Inference_Context
                       := Leander.Core.Inference.Initial_Context
                         (This.Type_Env);
                     B       : constant Leander.Core.Bindings.Reference :=
                                 Class.Bindings.Lookup
                                   (Leander.Names.Leander_Name (Methods (I)));
                     QT      : constant
                       Leander.Core.Qualified_Types.Reference :=
                         Class.Method_Scheme (Methods (I)).Fresh_Instance;
                     Scheme  : constant Leander.Core.Schemes.Reference :=
                                 Leander.Core.Schemes.Quantify
                                   (QT.all.Get_Tyvars, QT);
                     Default_Name : constant String :=
                       "default:" & Core.To_String (Class.Id) & ":"
                       & Core.To_String (Methods (I));
                     --  Named for the default, not the method: a default
                     --  that uses its own method -- Enum's enumFromTo,
                     --  through [fromEnum x .. fromEnum y] -- means the
                     --  method at whatever type it is used at, found
                     --  through a dictionary. Under the method's own name
                     --  the binding would look recursive and be tied to
                     --  itself, looping at this type forever (#94).
                     Explicit : constant Leander.Core.Bindings.Reference :=
                                  Leander.Core.Bindings.Explicit_Binding
                                    (Core.To_Varid (Default_Name),
                                     B.Alts, Scheme);
                     Builder      : Leander.Core.Binding_Groups
                       .Instance_Builder;
                     Group        : Leander.Core.Binding_Groups.Reference;
                  begin
                     Builder.Add_Explicit_Bindings ([Explicit]);
                     Group := Builder.Get_Binding_Group;
                     Set_Defaulting (Method_Context);
                     Leander.Core.Binding_Groups.Inference.Infer
                       (Method_Context, Group);
                     Explicit.Update_Type (Method_Context);

                     declare
                        Tree : Leander.Calculus.Tree :=
                                 Explicit.To_Calculus
                                   (Method_Context, This'Unchecked_Access);
                        Seen : Name_Sets.Set;
                        Full_Predicates : Leander.Core.Predicates
                          .Predicate_Array
                            (1 .. Method_Context.Current_Predicates'Length
                                  + Explicit.Dictionaries'Length);
                        Full_Count      : Natural := 0;
                     begin
                        --  The class's own predicate always comes first,
                        --  whether or not the body raised it: a default
                        --  that uses no method of its class (greety _ =
                        --  "default") raises none, and without it the
                        --  scheme says nothing about which type is the
                        --  class's, so an instance cannot specialise it to
                        --  itself (Elaborate_Instance matches on exactly
                        --  this predicate; issue #126).  The declared
                        --  context is in the same type variables as the
                        --  body, having been instantiated with it.
                        for D of Explicit.Dictionaries loop
                           if D.Class_Name = Core.To_String (Class.Id) then
                              declare
                                 P : constant Leander.Core.Predicates.Instance :=
                                       Leander.Core.Predicates.Predicate
                                         (D.Class_Id,
                                          Leander.Core.Types.Reference
                                            (D.Get_Type.Apply
                                               (Method_Context
                                                  .Current_Substitution)));
                              begin
                                 Seen.Include ("<" & P.Show & ">");
                                 Full_Count := Full_Count + 1;
                                 Full_Predicates (Full_Count) := P;
                              end;
                           end if;
                        end loop;

                        --  Then the rest of the declared context, which is
                        --  the method's own -- Integral b, in
                        --  floor :: Integral b => a -> b -- in declared
                        --  order: a use site applies those dictionaries
                        --  after the class's (issue #192).  A superclass
                        --  of any of these that the body uses -- Ord b,
                        --  for floor's (<) -- is selected from it, as for
                        --  any binding, rather than becoming a parameter
                        --  that no use site supplies.
                        for D of Explicit.Dictionaries loop
                           declare
                              P : constant Leander.Core.Predicates.Instance :=
                                    Leander.Core.Predicates.Predicate
                                      (D.Class_Id,
                                       Leander.Core.Types.Reference
                                         (D.Get_Type.Apply
                                            (Method_Context
                                               .Current_Substitution)));
                              Dict : constant String := "<" & P.Show & ">";
                           begin
                              if not Seen.Contains (Dict) then
                                 Seen.Include (Dict);
                                 Full_Count := Full_Count + 1;
                                 Full_Predicates (Full_Count) := P;
                              end if;
                           end;
                        end loop;

                        Tree := Leander.Core.Expressions.Supply_Superclasses
                          (Tree, Full_Predicates (1 .. Full_Count),
                           Method_Context, This'Unchecked_Access);

                        --  The Type_Env scheme recorded for this default
                        --  must describe exactly the dictionary parameters
                        --  Tree gets wrapped in below -- not the method's
                        --  own (narrower) published signature. A default's
                        --  body can need a superclass dictionary its method
                        --  signature never mentions (e.g. Ord's "compare"
                        --  default calls Eq's "=="), since Haskell
                        --  signatures don't restate superclass constraints;
                        --  only inferring the body
                        --  (Method_Context.Current_Predicates, just below)
                        --  reveals the full set.
                        --
                        --  Collect first (forward, deduplicated), THEN wrap
                        --  in reverse: a reference to this value elsewhere
                        --  (Core.Expressions.To_Calculus's EVar case)
                        --  applies one Dict_Expr argument per predicate in
                        --  this same forward array order, and the first
                        --  argument applied always binds a curried
                        --  function's outermost (first) parameter -- so the
                        --  outermost Lambda here must be the array's first
                        --  entry, requiring the wrap itself to run
                        --  last-to-first.
                        for P of Method_Context.Current_Predicates loop
                           if P.Get_Type.all.Get_Tyvars'Length > 0 then
                              declare
                                 Dict : constant String :=
                                   "<" & P.Show & ">";
                              begin
                                 if not Seen.Contains (Dict)
                                   and then Leander.Calculus.Has_Reference
                                     (Tree, Dict)
                                 then
                                    Seen.Include (Dict);
                                    Full_Count := Full_Count + 1;
                                    Full_Predicates (Full_Count) := P;
                                 end if;
                              end;
                           end if;
                        end loop;
                        for P of reverse Full_Predicates (1 .. Full_Count)
                        loop
                           Tree :=
                             Leander.Calculus.Lambda ("<" & P.Show & ">", Tree);
                        end loop;
                        This.Values.Insert
                          (Leander.Names.To_Leander_Name (Default_Name),
                           Tree);
                        declare
                           --  QT (from before Infer ran) is useless here:
                           --  it holds its own, separate fresh instantiation
                           --  of Scheme, unrelated to the ALSO-separate one
                           --  Infer_Explicit_Binding allocates internally
                           --  when it processes Explicit (Fresh_Instance
                           --  allocates new type variables on every call,
                           --  and Leander's types are immutable trees per
                           --  share/leander/docs/type-inference.md, so
                           --  neither unification nor Method_Context's
                           --  substitution ever touches QT's own copy).
                           --  Method_Context.Binding, called on the Alt
                           --  itself, reads the resolved type from the
                           --  SAME instantiation inference actually used.
                           Resolved_Type : constant
                             Leander.Core.Types.Reference :=
                               Method_Context.Binding
                                 (Explicit.Alts (1)).Apply
                                   (Method_Context.Current_Substitution);
                           Full_QT : constant
                             Leander.Core.Qualified_Types.Reference :=
                               Leander.Core.Qualified_Types.Qualified_Type
                                 (Full_Predicates (1 .. Full_Count),
                                  Resolved_Type);
                           Full_Scheme : constant
                             Leander.Core.Schemes.Reference :=
                               Leander.Core.Schemes.Quantify
                                 (Full_QT.all.Get_Tyvars, Full_QT);
                        begin
                           This.Type_Env :=
                             This.Type_Env.Compose
                               (Core.To_Varid (Default_Name), Full_Scheme);
                        end;
                     end;
                  end;
               end if;
            end loop;
         end;
      end loop;

      --  An imported class sits in This.Classes under its qualified name
      --  and, when visible, its bare one too; its instances are elaborated
      --  once (issue #122).
      declare
         Seen : Name_Sets.Set;
      begin
         for Class of This.Classes loop
            if not Seen.Contains (Core.To_String (Class.Id))
              and then This.Instances.Contains
                (Leander.Names.Leander_Name (Class.Id))
            then
               Seen.Include (Core.To_String (Class.Id));
               for Inst of This.Instances.Element
                 (Leander.Names.Leander_Name (Class.Id))
               loop
                  Elaborate_Instance (Class, Inst);
               end loop;
            end if;
         end loop;
      end;
   end Elaborate;

   -----------
   -- Error --
   -----------

   procedure Error
     (Message : String)
   is
   begin
      Leander.Errors.Report ("", 0, 0, Message);
   end Error;

   ------------
   -- Exists --
   ------------

   overriding function Exists
     (This  : Instance;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean
   is
      N : constant String := Leander.Names.To_String (Name);
   begin
      case Class is
         when Constructor =>
            return This.Cons.Contains (N);
         when Type_Constructor =>
            return This.Tycons.Contains (N);
         when Variable_Binding =>
            return False;
         when Class_Binding =>
            return This.Classes.Contains (N);
      end case;
   end Exists;

   --------------------
   -- Linking_Import --
   --------------------

   function Linking_Import
     (This  : Instance'Class;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Reference
   is
   begin
      for Import of This.Imports loop
         if Import.Reaches (Name, Class) then
            return Import;
         end if;
      end loop;
      raise Constraint_Error with
        "module " & This.Name'Image & " cannot reach "
        & Leander.Names.To_String (Name);
   end Linking_Import;

   -------------
   -- Reaches --
   -------------

   overriding function Reaches
     (This  : Instance;
      Name  : Leander.Names.Leander_Name;
      Class : Element_Class)
      return Boolean
   is
   begin
      return This.Exists (Name, Class)
        or else (for some Import of This.Imports =>
                   Import.Reaches (Name, Class));
   end Reaches;

   --------------------
   -- Foreign_Export --
   --------------------

   overriding procedure Foreign_Export
     (This      : in out Instance;
      Name      : String;
      Binding   : String;
      Signature : Leander.Core.Types.Reference)
   is
      use Ada.Strings.Unbounded;
   begin
      This.Foreign_Exports.Insert
        (Name,
         Foreign_Export_Record'
           (Binding   => To_Unbounded_String (This.Canonical_Name (Binding)),
            Module    =>
              To_Unbounded_String (Leander.Names.To_String (This.Name)),
            Signature => Signature));
   end Foreign_Export;

   --------------------------
   -- Foreign_Export_Names --
   --------------------------

   overriding function Foreign_Export_Names
     (This : Instance)
      return Leander.Names.Name_Array
   is
      Result : Leander.Names.Name_Array
        (1 .. Natural (This.Foreign_Exports.Length));
      Count  : Natural := 0;
   begin
      for Position in This.Foreign_Exports.Iterate loop
         Count := Count + 1;
         Result (Count) :=
           Leander.Names.To_Leander_Name
             (Foreign_Export_Maps.Key (Position));
      end loop;
      return Result;
   end Foreign_Export_Names;

   --------------------
   -- Foreign_Import --
   --------------------

   overriding procedure Foreign_Import
     (This         : in out Instance;
      Name         : String;
      Foreign_Name : String;
      Signature    : Leander.Core.Types.Reference)
   is
   begin
      This.Values.Insert
        (Leander.Names.To_Leander_Name (Name),
         Leander.Calculus.Symbol (Foreign_Name));
      This.Own.Include (Name);
      --  Quantified like any signature: a primitive such as #primSeq ::
      --  a -> b -> b is polymorphic, not tied to one a and b shared by
      --  every use and by the enclosing scope.
      This.Type_Env :=
        This.Type_Env.Compose
          (Core.To_Varid (Name),
           Leander.Core.Schemes.Quantify
             (Signature.Get_Tyvars, [], Signature));
   end Foreign_Import;

   -----------------------
   -- Set_Default_Types --
   -----------------------

   overriding procedure Set_Default_Types
     (This  : in out Instance;
      Types : Leander.Core.Types.Type_Array)
   is
   begin
      This.Has_Defaults := True;
      This.Defaults.Clear;
      for T of Types loop
         This.Defaults.Append (Nullable_Type_Reference (T));
      end loop;
   end Set_Default_Types;

   -----------------
   -- Set_Scheme --
   -----------------

   overriding procedure Set_Scheme
     (This   : in out Instance;
      Name   : String;
      Scheme : Leander.Core.Schemes.Reference)
   is
   begin
      This.Type_Env := This.Type_Env.Compose (Name, Scheme);
      This.Own.Include (Name);
   end Set_Scheme;

   ------------
   -- Import --
   ------------

   --------------
   -- Imported --
   --------------

   overriding function Imported (This : Instance) return Reference_Array is
   begin
      return Result : Reference_Array (1 .. Natural (This.Imports.Length)) do
         declare
            Index : Natural := 0;
         begin
            for Env of This.Imports loop
               Index := Index + 1;
               Result (Index) := Env;
            end loop;
         end;
      end return;
   end Imported;

   overriding procedure Import
     (This    : in out Instance;
      Env     : not null access Abstraction'Class;
      Mode    : Import_Visibility := All_Names;
      Types   : Leander.Names.Name_Array := [];
      Values  : Leander.Names.Name_Array := [])
   is
      E : Instance'Class renames Instance'Class (Env.all);

      Wholesale : constant Boolean :=
                    Mode = All_Names
                    and then E.Exports_All
                    and then E.Imports.Is_Empty;
      --  E's whole chain is what an importer gets only when every entry in
      --  it is E's own: whatever E inherited passes on only as a re-export
      --  (#168).  In practice that is the Prelude, which imports nothing.

      function Passes
        (Key   : String;
         Space : Export_Space)
         return Boolean
      is (if E.Own.Contains (Key)
          then E.Is_Exported (Key, Space)
          else not Is_Prefixable (Key) and then E.Is_Exported (Key, Space));
      --  Whether E's entry under Key passes to an importer as it stands:
      --  E's own exports, and built-in syntax and synthetic names, which
      --  are in scope everywhere.  What E inherited under any other name
      --  stays with E (Haskell 2010, section 5.2; #168), unless E's export
      --  list re-exports it, which is taken from E.Reexports below.

      function Canonical (Name : String) return String
      is (if E.Own.Contains (Name) then E.Canonical_Name (Name) else Name);

      function Visible
        (Name  : String;
         Space : Export_Space)
         return Boolean;

      procedure Note_Origin
        (Key    : String;
         Origin : String;
         Space  : Export_Space);
      --  Key, a bare name this import is inserting, stands for what
      --  importers of E's declaring module hold under Origin.

      -------------
      -- Visible --
      -------------

      function Visible
        (Name  : String;
         Space : Export_Space)
         return Boolean
      is
         Listed : Boolean := False;
      begin
         if not Is_Prefixable (Name)
           or else (not E.Own.Contains (Name)
                    and then not E.Reexports (Space).Contains (Name))
         then
            --  Built-in syntax and synthetic names: an import list never
            --  speaks about them, and a qualified import or an empty list
            --  does not take them out of scope (#163). The Prelude
            --  declares the list type and the unit and tuple types itself.
            return True;
         end if;

         case Mode is
            when All_Names =>
               return True;
            when No_Names =>
               return False;
            when Only_Names | Except_Names =>
               declare
                  List : constant Leander.Names.Name_Array :=
                           (if Space = Type_Names then Types else Values);
               begin
                  for N of List loop
                     if Leander.Names.To_String (N) = Name then
                        Listed := True;
                     end if;
                  end loop;
               end;
               return (if Mode = Only_Names then Listed else not Listed);
         end case;
      end Visible;

      -----------------
      -- Note_Origin --
      -----------------

      procedure Note_Origin
        (Key    : String;
         Origin : String;
         Space  : Export_Space)
      is
      begin
         if Origin /= Key and then not This.Origins (Space).Contains (Key)
         then
            This.Origins (Space).Insert (Key, Origin);
         end if;
      end Note_Origin;

      procedure Add_Tycon
        (Key    : String;
         DT     : Leander.Data_Types.Reference;
         Origin : String);
      procedure Add_Con
        (Key    : String;
         Con    : Con_Record;
         Origin : String);
      procedure Add_Class
        (Key    : String;
         C      : Leander.Core.Type_Classes.Reference;
         Origin : String);
      procedure Add_Synonym
        (Key     : String;
         Synonym : String;
         Origin  : String);
      --  Insert under Key unless something is there already: the first
      --  import of a name wins.  Origin is noted only for an insertion.

      -----------------
      -- Add_Synonym --
      -----------------

      procedure Add_Synonym
        (Key     : String;
         Synonym : String;
         Origin  : String) is
      begin
         if not This.Synonyms.Contains (Key) then
            This.Synonyms.Insert (Key, Synonym);
            Note_Origin (Key, Origin, Type_Names);
         end if;
      end Add_Synonym;

      ---------------
      -- Add_Class --
      ---------------

      procedure Add_Class
        (Key    : String;
         C      : Leander.Core.Type_Classes.Reference;
         Origin : String) is
      begin
         if not This.Classes.Contains (Key) then
            This.Classes.Insert (Key, C);
            Note_Origin (Key, Origin, Type_Names);
         end if;
      end Add_Class;

      -------------
      -- Add_Con --
      -------------

      procedure Add_Con
        (Key    : String;
         Con    : Con_Record;
         Origin : String) is
      begin
         if not This.Cons.Contains (Key) then
            This.Cons.Insert (Key, Con);
            Note_Origin (Key, Origin, Value_Names);
         end if;
      end Add_Con;

      ---------------
      -- Add_Tycon --
      ---------------

      procedure Add_Tycon
        (Key    : String;
         DT     : Leander.Data_Types.Reference;
         Origin : String) is
      begin
         if not This.Tycons.Contains (Key) then
            This.Tycons.Insert (Key, DT);
            Note_Origin (Key, Origin, Type_Names);
         end if;
      end Add_Tycon;

   begin
      This.Imports.Append (Reference (Env));

      for Position in E.Tycons.Iterate loop
         declare
            Bare : constant String := Tycon_Maps.Key (Position);
            Key  : constant String := Canonical (Bare);
         begin
            if Passes (Bare, Type_Names) then
               Add_Tycon (Key, Tycon_Maps.Element (Position), Key);
               if Visible (Bare, Type_Names) then
                  Add_Tycon (Bare, Tycon_Maps.Element (Position), Key);
               end if;
            end if;
         end;
      end loop;

      for Position in E.Cons.Iterate loop
         declare
            Bare : constant String := Con_Maps.Key (Position);
            Key  : constant String := Canonical (Bare);
         begin
            if Passes (Bare, Value_Names) then
               Add_Con (Key, Con_Maps.Element (Position), Key);
               if Visible (Bare, Value_Names) then
                  Add_Con (Bare, Con_Maps.Element (Position), Key);
               end if;
            end if;
         end;
      end loop;

      for Position in E.Classes.Iterate loop
         declare
            Bare : constant String := Type_Class_Maps.Key (Position);
            Key  : constant String := Canonical (Bare);
         begin
            if Passes (Bare, Type_Names) then
               Add_Class (Key, Type_Class_Maps.Element (Position), Key);
               if Visible (Bare, Type_Names) then
                  Add_Class (Bare, Type_Class_Maps.Element (Position), Key);
               end if;
            end if;
         end;
      end loop;

      for Position in E.Synonyms.Iterate loop
         declare
            Bare : constant String := String_Maps.Key (Position);
            Key  : constant String := Canonical (Bare);
         begin
            if Passes (Bare, Type_Names) then
               Add_Synonym (Key, String_Maps.Element (Position), Key);
               if Visible (Bare, Type_Names) then
                  Add_Synonym (Bare, String_Maps.Element (Position), Key);
               end if;
            end if;
         end;
      end loop;

      --  What E re-exports arrives under the key its declaring module
      --  gave it, so that the same entity has the same key however it
      --  was reached, and under its bare name when the import allows.
      for Space in Export_Space loop
         for Position in E.Reexports (Space).Iterate loop
            declare
               Name   : constant String := String_Maps.Key (Position);
               Key    : constant String := String_Maps.Element (Position);
               Origin : constant String := E.Origin (Key, Space);
               Bare   : constant Boolean := Visible (Name, Space);
            begin
               case Space is
                  when Type_Names =>
                     if E.Tycons.Contains (Key) then
                        Add_Tycon (Origin, E.Tycons (Key), Origin);
                        if Bare then
                           Add_Tycon (Name, E.Tycons (Key), Origin);
                        end if;
                     end if;
                     if E.Classes.Contains (Key) then
                        Add_Class (Origin, E.Classes (Key), Origin);
                        if Bare then
                           Add_Class (Name, E.Classes (Key), Origin);
                        end if;
                     end if;
                     if E.Synonyms.Contains (Key) then
                        Add_Synonym (Origin, E.Synonyms (Key), Origin);
                        if Bare then
                           Add_Synonym (Name, E.Synonyms (Key), Origin);
                        end if;
                     end if;
                  when Value_Names =>
                     if E.Cons.Contains (Key) then
                        Add_Con (Origin, E.Cons (Key), Origin);
                        if Bare then
                           Add_Con (Name, E.Cons (Key), Origin);
                        end if;
                     end if;
               end case;
            end;
         end loop;
      end loop;

      --  The whole chain in one link, when nothing has to be held back.
      --  Composing the Prelude's ~250 names individually would build a
      --  chain that deep, and Lookup walks it linearly on every inference
      --  miss. An import list or an export list means going name by name
      --  instead, because the chain cannot be composed selectively.
      if Wholesale then
         This.Type_Env := This.Type_Env.Compose (E.Type_Env);
      end if;

      --  Collected into one link rather than composed name by name:
      --  Compose (Name, Scheme) allocates a link apiece and Lookup walks
      --  the chain linearly, once per EVar and ECon, so a module the size
      --  of the Prelude would otherwise put a 250-deep walk in front of
      --  every inference miss.
      declare
         Imported : Leander.Core.Type_Env.Builder;
         Any      : Boolean := False;

         procedure Take
           (Name   : Leander.Names.Leander_Name;
            Scheme : Leander.Core.Schemes.Reference);

         ----------
         -- Take --
         ----------

         procedure Take
           (Name   : Leander.Names.Leander_Name;
            Scheme : Leander.Core.Schemes.Reference)
         is
            Bare : constant String := Leander.Names.To_String (Name);
            Key  : constant String := Canonical (Bare);
         begin
            if not Passes (Bare, Value_Names) then
               --  Withheld, but generated code refers to it by its key,
               --  which no source can name: it is held under that alone.
               if Key = "Prelude." & Bare
                 and then Leander.Prelude_Names.Generated_Only (Bare)
               then
                  Imported.Insert (Key, Scheme);
                  Any := True;
               end if;
               return;
            end if;

            if Key /= Bare then
               Imported.Insert (Key, Scheme);
               Any := True;
            end if;

            if Visible (Bare, Value_Names) then
               Note_Origin (Bare, Key, Value_Names);
               if not Wholesale then
                  Imported.Insert (Bare, Scheme);
                  Any := True;
               end if;
            end if;
         end Take;

      begin
         --  Taken from the chain itself rather than from Declared_Names:
         --  a module's Type_Env also carries entries nothing declared by
         --  name -- instance dictionaries, generic defaults, the schemes
         --  inference saved -- and rebuilding from the declared set alone
         --  silently drops every one of them.
         E.Type_Env.Iterate (Take'Access);

         for Position in E.Reexports (Value_Names).Iterate loop
            declare
               Name : constant String := String_Maps.Key (Position);
               Key  : constant Leander.Names.Leander_Name :=
                        Leander.Names.To_Leander_Name
                          (String_Maps.Element (Position));
               Origin : constant String :=
                          E.Origin (String_Maps.Element (Position),
                                    Value_Names);
            begin
               if E.Type_Env.Contains (Key) then
                  Imported.Insert (Origin, E.Type_Env.Element (Key));
                  if Visible (Name, Value_Names) then
                     Imported.Insert (Name, E.Type_Env.Element (Key));
                     Note_Origin (Name, Origin, Value_Names);
                  end if;
                  Any := True;
               end if;
            end;
         end loop;

         if Any then
            This.Type_Env := This.Type_Env.Compose (Imported);
         end if;
      end;

      --  Foreign exports pass whatever the import says: they are what a
      --  host can call, not names a module writes (ADR 0004). The same
      --  export reached twice, as through two modules that both import
      --  its own, is one export; two of the same name are an error.
      for Position in E.Foreign_Exports.Iterate loop
         declare
            use type Ada.Strings.Unbounded.Unbounded_String;
            Name  : constant String := Foreign_Export_Maps.Key (Position);
            Entry_Record : constant Foreign_Export_Record :=
                             Foreign_Export_Maps.Element (Position);
         begin
            if not This.Foreign_Exports.Contains (Name) then
               This.Foreign_Exports.Insert (Name, Entry_Record);
            elsif This.Foreign_Exports.Element (Name).Binding
              /= Entry_Record.Binding
            then
               Error ("foreign export """ & Name & """ is declared by both "
                      & Ada.Strings.Unbounded.To_String
                          (This.Foreign_Exports.Element (Name).Module)
                      & " and "
                      & Ada.Strings.Unbounded.To_String
                          (Entry_Record.Module));
            end if;
         end;
      end loop;
   end Import;

   ------------
   -- Lookup --
   ------------

   overriding function Get_Bound_Calculus
     (This : in out Instance;
      Name : String)
      return Leander.Calculus.Tree
   is
      Local : constant String := This.Local_Name (Name);
      L     : constant Leander.Names.Leander_Name :=
                Leander.Names.To_Leander_Name (Local);
      --  Code refers to a module's own declarations by their link names,
      --  which are canonical (#166).

      function Do_Get return Leander.Calculus.Tree;

      function Link (Ref : String) return String
      is (This.Link_Name (Ref));

      function Linked
        (Tree : Leander.Calculus.Tree)
         return Leander.Calculus.Tree
      is (Leander.Calculus.Rename_Free (Tree, Link'Access));
      --  Tree, one of this module's own, with every name it refers to
      --  replaced by the name the machine binds it under.  What an import
      --  hands back has been through its own Linked already.

      function Is_Mutually_Recursive
        (Binding : Leander.Core.Bindings.Reference)
         return Boolean
      is (This.Bindings.Component
            (This.Bindings.Component_Of (Binding.Name))'Length > 1);
      --  Binding shares its dependency component with another binding.

      ------------
      -- Do_Get --
      ------------

      function Do_Get return Leander.Calculus.Tree is
      begin
         if This.Values.Contains (L) then
            if not This.Linked.Contains (Local) then
               This.Values.Replace (L, Linked (This.Values.Element (L)));
               This.Linked.Include (Local);
            end if;
            return This.Values.Element (L);
         else
            declare
               use type Leander.Core.Bindings.Reference;
               use type Leander.Core.Binding_Groups.Reference;
               --  A module built from its image has no bindings: what it
               --  declares is in the image, and only what it imported is
               --  left to find here (#167).
               Binding : constant Leander.Core.Bindings.Reference :=
                           (if This.Bindings = null then null
                            else This.Bindings.Lookup (L));
            begin
               if Binding = null then
                  for Import of This.Imports loop
                     declare
                        Inner : constant String := Import.Local_Name (Name);
                     begin
                        if Import.Variable_Binding_Exists (Inner) then
                           return Import.Get_Bound_Calculus (Inner);
                        end if;
                     end;
                  end loop;
                  raise Constraint_Error with
                    "undefined: " & Name;
               elsif Is_Mutually_Recursive (Binding) then
                  --  Each member refers to the others by name, so compiling
                  --  them one by one would need each to be installed before
                  --  the next.  Instead each is its own field of a tuple of
                  --  the whole group, which refers to none of them.  Every
                  --  member carries a copy of the group.
                  This.Context.Clear_Predicates;
                  declare
                     C       : constant Positive :=
                                 This.Bindings.Component_Of (Binding.Name);
                     Members : constant Leander.Core.Bindings.Reference_Array :=
                                 This.Bindings.Component (C);
                     Index   : Positive := 1;
                  begin
                     while Members (Members'First + Index - 1) /= Binding loop
                        Index := Index + 1;
                     end loop;

                     declare
                        Tree : constant Leander.Calculus.Tree :=
                                 Leander.Calculus.Apply
                                   (Leander.Core.Expressions.Recursive_Component
                                      (This.Bindings, C,
                                       This.Context, This'Access),
                                    Leander.Core.Expressions.Projection
                                      (Index, Members'Length));
                     begin
                        This.Values.Insert (L, Linked (Tree));
                        This.Linked.Include (Local);
                        return This.Values.Element (L);
                     end;
                  end;
               else
                  This.Context.Clear_Predicates;
                  declare
                     Tree : Leander.Calculus.Tree :=
                               Binding.To_Calculus
                                 (This.Context, This'Access,
                                  Tie_Recursion => not Binding.Is_Explicit);
                     Seen : Name_Sets.Set;
                  begin
                     --  A binding takes one dictionary per predicate of its
                     --  scheme, in the scheme's order, which is what a use
                     --  site applies -- an explicit binding's declared
                     --  context, an implicit one's inferred one (#129,
                     --  #82).  A superclass of one of them is selected from
                     --  it rather than passed.
                     declare
                        Declared : constant Leander.Core.Predicates
                          .Predicate_Array := Binding.Dictionaries;
                        Dicts    : constant Leander.Core.Predicates
                          .Predicate_Array (1 .. Declared'Length) :=
                            [for I in 1 .. Declared'Length =>
                               Leander.Core.Predicates.Predicate
                                 (Declared (Declared'First + I - 1)
                                    .Class_Id,
                                  Leander.Core.Types.Reference
                                    (Declared (Declared'First + I - 1)
                                       .Get_Type.Apply
                                         (This.Context
                                            .Current_Substitution)))];
                     begin
                        Tree := Leander.Core.Expressions.Supply_Superclasses
                          (Tree, Dicts, This.Context, This'Access);
                        for P of reverse Dicts loop
                           Seen.Include ("<" & P.Show & ">");
                           Tree := Leander.Calculus.Lambda
                             ("<" & P.Show & ">", Tree);
                        end loop;
                     end;

                     --  Anything else an implicit binding's body still
                     --  refers to, as before.
                     for P of This.Context.Current_Predicates loop
                        if P.Get_Type.all.Get_Tyvars'Length > 0
                          and then not Binding.Is_Explicit
                          and then Leander.Calculus.Has_Reference
                            (Tree, "<" & P.Show & ">")
                        then
                           declare
                              Dict : constant String :=
                                "<" & P.Show & ">";
                           begin
                              if not Seen.Contains (Dict) then
                                 Seen.Include (Dict);
                                 Tree :=
                                   Leander.Calculus.Lambda
                                     (Dict, Tree);
                              end if;
                           end;
                        end if;
                     end loop;
                     --  An explicit binding's recursive uses apply its
                     --  dictionaries, so its name must denote the binding
                     --  outside the dictionary lambdas just added.
                     if Binding.Is_Explicit and then Binding.Is_Recursive then
                        Tree := Binding.Tie (Tree);
                     end if;
                     --  One of this module's foreign exports forces its
                     --  result (ADR 0004, section 2).
                     if Leander.Names.Is_Export_Binding (Local) then
                        declare
                           use type Ada.Strings.Unbounded.Unbounded_String;
                           Export : constant String :=
                                      Leander.Names.Export_Of_Binding (Local);
                        begin
                           if This.Foreign_Exports.Contains (Export)
                             and then This.Foreign_Exports.Element (Export)
                                        .Binding
                                      = This.Canonical_Name (Local)
                           then
                              Tree := Leander.Calculus.Apply
                                (Leander.Export_Wrappers.Wrapper
                                   (This.Foreign_Exports.Element (Export)
                                      .Signature,
                                    Run_IO =>
                                      (if Leander.Names.To_String (This.Name)
                                            = "Prelude"
                                       then "runIO"
                                       else "Prelude.runIO")),
                                 Tree);
                           end if;
                        end;
                     end if;
                     This.Values.Insert (L, Linked (Tree));
                     This.Linked.Include (Local);
                     return This.Values.Element (L);
                  end;
               end if;
            end;
         end if;
      end Do_Get;

   begin
      --  Compiling a binding to calculus infers types that are transient
      --  (ADR 0001): the surviving artifact is the off-arena Calculus.Tree
      --  cached in This.Values.  Predicates left on the shared context
      --  reference scratch types, so clear them before the reset.
      Leander.Core.Types.Begin_Scratch;
      return Result : constant Leander.Calculus.Tree := Do_Get do
         This.Context.Clear_Predicates;
         Leander.Core.Types.End_Scratch;
      end return;
   exception
      when others =>
         This.Context.Clear_Predicates;
         Leander.Core.Types.End_Scratch;
         raise;
   end Get_Bound_Calculus;

   ---------------------
   -- New_Environment --
   ---------------------

   function New_Environment (Name : String) return Reference is
   begin
      return new Instance'
        (Name     => Leander.Names.To_Leander_Name (Name),
         Type_Env => Core.Type_Env.Empty,
         Values   => new Value_Maps.Map,
         others   => <>);
   end New_Environment;

   ---------------
   -- Get_Class --
   ---------------

   overriding function Get_Class
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Core.Type_Classes.Reference
   is
      Key : constant String := Core.To_String (Id);
   begin
      if This.Classes.Contains (Key) then
         return This.Classes (Key);
      end if;
      return Linking_Import
        (This, Leander.Names.Leander_Name (Id), Class_Binding)
          .Get_Class (Id);
   end Get_Class;

   -------------------
   -- Get_Instances --
   -------------------

   overriding function Get_Instances
     (This : Instance;
      Id   : Leander.Core.Conid)
      return Leander.Core.Type_Instances.Reference_Array
   is
      use type Leander.Core.Type_Instances.Reference_Array;

      function Local_Instances
        return Leander.Core.Type_Instances.Reference_Array
      is
      begin
         if not This.Instances.Contains
              (Leander.Names.Leander_Name (Id))
         then
            return [];
         end if;
         declare
            Name renames Leander.Names.Leander_Name (Id);
            List : constant Instance_Lists.List :=
                     This.Instances.Element (Name);
            Last : Natural := 0;
         begin
            return R : Leander.Core.Type_Instances.Reference_Array
              (1 .. Natural (List.Length))
            do
               for Inst of List loop
                  Last := Last + 1;
                  R (Last) := Inst.Element;
               end loop;
               pragma Assert (Last = R'Last);
            end return;
         end;
      end Local_Instances;

      function Imported_Instances
        (Cursor : Import_Lists.Cursor)
         return Leander.Core.Type_Instances.Reference_Array
      is
      begin
         if not Import_Lists.Has_Element (Cursor) then
            return [];
         end if;
         return Import_Lists.Element (Cursor).Get_Instances (Id)
           & Imported_Instances (Import_Lists.Next (Cursor));
      end Imported_Instances;

   begin
      return Local_Instances & Imported_Instances (This.Imports.First);
   end Get_Instances;

   ----------------
   -- Type_Class --
   ----------------

   overriding procedure Type_Class
     (This  : in out Instance;
      Class : Leander.Core.Type_Classes.Reference)
   is
      Methods : constant Core.Varid_Array :=
                  Class.Methods;
      Supers  : constant Core.Conid_Array := Class.Super_Classes;

      --  A dictionary is a Scott tuple of the class's methods followed by
      --  the dictionaries of its direct superclasses, in declared order
      --  (issue #129).  Field I of Field_Count is selected by
      --  \$inst. $inst (\1 .. Field_Count. I).
      Field_Count : constant Natural := Methods'Length + Supers'Length;

      function Selector (Field : Positive) return Leander.Calculus.Tree;

      --------------
      -- Selector --
      --------------

      function Selector (Field : Positive) return Leander.Calculus.Tree is
         E : Leander.Calculus.Tree := Leander.Calculus.Symbol (Field);
      begin
         for J in reverse 1 .. Field_Count loop
            E := Leander.Calculus.Lambda (J, E);
         end loop;
         return Leander.Calculus.Lambda
           ("$inst",
            Leander.Calculus.Apply (Leander.Calculus.Symbol ("$inst"), E));
      end Selector;

   begin
      This.Classes.Insert (Core.To_String (Class.Id), Class);
      This.Own.Include (Core.To_String (Class.Id));
      for I in Methods'Range loop
         This.Own.Include (Core.To_String (Methods (I)));
      end loop;
      for I in Methods'Range loop
         This.Type_Env :=
           This.Type_Env.Compose
             (Methods (I),
              Class.Method_Scheme (Methods (I)));
         This.Values.Insert
           (Leander.Names.Leander_Name (Methods (I)),
            Selector (I - Methods'First + 1));
         This.Values.Insert
           (Leander.Names.To_Leander_Name
              (Leander.Core.Type_Classes.Method_Selector_Name
                 (Class.Id, Methods (I))),
            Selector (I - Methods'First + 1));
      end loop;

      --  "$super:Ord:Eq" selects an Ord dictionary's Eq dictionary.  A
      --  "$" name is never module-qualified, so an importer reaches it by
      --  linkage like the method selectors.
      for I in Supers'Range loop
         This.Values.Insert
           (Leander.Names.To_Leander_Name
              (Leander.Core.Type_Classes.Superclass_Selector_Name
                 (Class.Id, Supers (I))),
            Selector (Methods'Length + I - Supers'First + 1));
      end loop;
   end Type_Class;

   -------------------
   -- Type_Instance --
   -------------------

   overriding procedure Type_Instance
     (This          : in out Instance;
      Class_Id      : Leander.Core.Conid;
      Constraints   : Leander.Core.Predicates.Predicate_Array;
      Instance_Type : Leander.Core.Types.Reference;
      Bindings      : Leander.Core.Binding_Groups.Reference)
   is
      Inst       : constant Core.Type_Instances.Reference :=
                     Core.Type_Instances.Make_Instance
                       (Constraints,
                        Core.Predicates.Predicate (Class_Id, Instance_Type));
      Rec        : constant Instance_Record := Instance_Record'
        (Element    => Inst,
         Bindings   => Bindings,
         Dictionary => <>);
      Class_Name : constant Leander.Names.Leander_Name :=
                     Leander.Names.Leander_Name (Class_Id);
   begin
      if not This.Instances.Contains (Class_Name) then
         This.Instances.Insert (Class_Name, [Rec]);
      else
         declare
            List : Instance_Lists.List	:= This.Instances.Element (Class_Name);
         begin
            List.Append (Rec);
            This.Instances.Replace (Class_Name, List);
         end;
      end if;

   end Type_Instance;

   ---------------------
   -- Label_Data_Type --
   ---------------------

   overriding function Label_Data_Type
     (This  : Instance;
      Label : String)
      return Leander.Data_Types.Reference
   is
   begin
      for DT of This.Tycons loop
         if DT.Has_Label (Label) then
            return DT;
         end if;
      end loop;
      return null;
   end Label_Data_Type;

end Leander.Environment;
