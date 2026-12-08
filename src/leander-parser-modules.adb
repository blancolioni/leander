with Ada.Containers.Vectors;
with Interfaces;

with Leander.Errors;
with Leander.Images;
with Leander.Prelude_Names;
with Leander.Core;
with Leander.Core.Types;
with Leander.Data_Types;
with Leander.Environment.Prelude;
with Leander.Source;

with Leander.Names;
with Leander.Scopes;
with Leander.Syntax.Modules;

with Leander.Parser.Declarations;
with Leander.Parser.Tokens;            use Leander.Parser.Tokens;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;

package body Leander.Parser.Modules is

   --  "qualified", "hiding" and "as" are contextual in Haskell and are
   --  deliberately not tokens. Leander.Parser.Lexical's Keywords string is
   --  positional against First_Keyword, so adding one shifts every later
   --  keyword; matching on Tok_Text follows the precedent set by the
   --  "skit" in a foreign import declaration.

   function At_Soft_Keyword
     (Word      : String;
      Followed  : Token)
      return Boolean
   is (Tok = Tok_Identifier
       and then Tok_Text = Word
       and then Next_Tok (1) = Followed);
   --  A contextual keyword only counts as one when what follows it fits,
   --  which is how Haskell keeps "import qualified" working for a module
   --  that happens to be called "qualified".

   procedure Parse_Export_List
     (Exports : in out Leander.Syntax.Modules.Export_List);

   procedure Apply_Exports
     (Context  : Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      Exports  : Leander.Syntax.Modules.Export_List;
      Location : Leander.Source.Source_Location);

   procedure Check_Deferred_Types
     (Context : Parse_Context'Class;
      Env     : Leander.Environment.Reference);
   --  Report each type name the module wrote that no type, class, synonym
   --  or primitive answers to, now that every declaration is in (#142).

   package Import_Vectors is
     new Ada.Containers.Vectors
       (Positive, Leander.Syntax.Modules.Import_Declaration,
        Leander.Syntax.Modules."=");

   function To_Array
     (Imports : Import_Vectors.Vector)
      return Leander.Images.Import_Array;

   procedure Parse_Import
     (Context  : in out Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      From_Dir : String;
      Prelude  : in out Boolean;
      Imports  : in out Import_Vectors.Vector);

   procedure Do_Import
     (Context  : in out Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      Name     : String;
      Alias    : String;
      From_Dir : String;
      Import   : Leander.Syntax.Modules.Import_Declaration);
   --  Load Name and bring it into Env. What the import declaration
   --  restricts is what may be written, so the decision it carries is
   --  passed to Environment.Import, which acts on it by choosing which
   --  keys a name arrives under rather than by removing anything.

   --------------------------
   -- Check_Deferred_Types --
   --------------------------

   procedure Check_Deferred_Types
     (Context : Parse_Context'Class;
      Env     : Leander.Environment.Reference)
   is
      procedure Check
        (Name     : String;
         Location : Leander.Source.Source_Location);

      -----------
      -- Check --
      -----------

      procedure Check
        (Name     : String;
         Location : Leander.Source.Source_Location)
      is
         Key : constant Leander.Names.Leander_Name :=
                 Leander.Names.To_Leander_Name (Name);
      begin
         if not Env.Exists (Key, Leander.Environment.Type_Constructor)
           and then not Env.Exists (Key, Leander.Environment.Class_Binding)
           and then Env.Synonym_Key (Name) = ""
           and then not Leander.Core.Types.Is_Primitive_Name (Name)
         then
            Report (Location, "unknown type constructor: " & Name);
         end if;
      end Check;

   begin
      Context.Scope.Iterate_Deferred_Types (Check'Access);
   end Check_Deferred_Types;

   -------------------
   -- Apply_Exports --
   -------------------

   procedure Apply_Exports
     (Context  : Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      Exports  : Leander.Syntax.Modules.Export_List;
      Location : Leander.Source.Source_Location)
   is
      use all type Leander.Environment.Export_Space;
      use type Leander.Environment.Reference;

      procedure Export
        (Item  : String;
         Space : Leander.Environment.Export_Space);

      procedure Export_Module (Module_Name : String);
      --  "module M" (Haskell 2010, section 5.2; #162): every entity in
      --  scope both as e and as M.e.  For this module's own name, that is
      --  its own declarations.  For another, it is what an import under
      --  the name M brought in unqualified: a name exported by that module
      --  that this one holds bare, and that stands for the same entity.

      function In_Scope
        (Item  : String;
         Space : Leander.Environment.Export_Space)
         return Boolean
      is (Env.Declares (Item) or else Env.Holds (Item, Space));
      --  For the parts of "T(..)": those of an imported T that are not in
      --  scope are not exported (section 5.2).

      -------------------
      -- Export_Module --
      -------------------

      procedure Export_Module (Module_Name : String) is
         Imported : constant Leander.Environment.Reference :=
                      Context.Scope.Module_Named (Module_Name);
      begin
         if Module_Name = Env.Name then
            for Name of Env.Declared_Names loop
               for Space in Leander.Environment.Export_Space loop
                  Env.Add_Export (Leander.Names.To_String (Name), Space);
               end loop;
            end loop;
            return;
         end if;

         if Imported = null then
            Report (Location,
                    "module " & Env.Name & " exports module " & Module_Name
                    & ", which it does not import");
            return;
         end if;

         for Space in Leander.Environment.Export_Space loop
            declare
               Names : constant Leander.Names.Name_Array :=
                         (if Imported.Exports_Everything
                          then Imported.Declared_Names
                          else Imported.Export_Names (Space));
            begin
               for N of Names loop
                  declare
                     Name : constant String := Leander.Names.To_String (N);
                  begin
                     if not Env.Declares (Name)
                       and then Env.Holds (Name, Space)
                       and then Imported.Is_Exported (Name, Space)
                       and then Env.Origin (Name, Space)
                                  = Imported.Export_Key (Name, Space)
                     then
                        Env.Add_Reexport (Name, Name, Space);
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Export_Module;

      function Is_Type_Or_Class (Item : String) return Boolean
      is (Env.Exists (Leander.Names.To_Leander_Name (Item),
                      Leander.Environment.Type_Constructor)
          or else Env.Exists (Leander.Names.To_Leander_Name (Item),
                              Leander.Environment.Class_Binding)
          or else Env.Synonym_Key (Item) /= "");

      ------------
      -- Export --
      ------------

      procedure Export
        (Item  : String;
         Space : Leander.Environment.Export_Space)
      is
      begin
         if Env.Declares (Item)
           and then (Space = Value_Names or else Is_Type_Or_Class (Item))
         then
            Env.Add_Export (Item, Space);
         elsif not Env.Declares (Item) and then Env.Holds (Item, Space) then
            --  Something this module imported, named in its list: a
            --  re-export (Haskell 2010, section 5.2; #168).
            Env.Add_Reexport (Item, Item, Space);
         else
            Report (Location,
                    "module " & Env.Name & " exports "
                    & (if Space = Type_Names then "type " else "")
                    & Item & ", which it neither declares nor imports");
         end if;
      end Export;

   begin
      Env.Start_Exports;

      for I in 1 .. Exports.Count loop
         declare
            Item : constant String := Exports.Name (I);
         begin
            if Exports.Is_Module_Export (I) then
               Export_Module (Item);
               goto Next_Entry;
            end if;

            --  A capitalised name standing alone is a type or a class: a
            --  constructor can only be named inside its type's
            --  parentheses (Haskell 2010, section 5.2).
            Export (Item,
                    (if Item (Item'First) in 'A' .. 'Z'
                     then Type_Names
                     else Value_Names));

            if Exports.Exports_Constructors (I) then
               --  "T(..)" means a data type's constructors or a class's
               --  methods, depending on what T turns out to be, and
               --  neither can be named until the declarations are in.
               if Env.Exists (Leander.Names.To_Leander_Name (Item),
                              Leander.Environment.Type_Constructor)
               then
                  declare
                     DT : constant Leander.Data_Types.Reference :=
                            Env.Data_Type (Leander.Core.To_Conid (Item));
                  begin
                     for J in 1 .. DT.Constructor_Count loop
                        declare
                           Con : constant String :=
                                   Leander.Core.To_String
                                     (DT.Constructor_Name (J));
                        begin
                           if In_Scope (Con, Value_Names) then
                              Export (Con, Value_Names);
                           end if;
                        end;
                     end loop;
                     for Label of DT.Labels loop
                        if In_Scope (Leander.Names.To_String (Label),
                                     Value_Names)
                        then
                           Export (Leander.Names.To_String (Label),
                                   Value_Names);
                        end if;
                     end loop;
                  end;
               elsif Env.Exists (Leander.Names.To_Leander_Name (Item),
                                 Leander.Environment.Class_Binding)
               then
                  for M of Env.Get_Class (Leander.Core.To_Conid (Item))
                             .Methods
                  loop
                     if In_Scope (Leander.Core.To_String (M), Value_Names)
                     then
                        Export (Leander.Core.To_String (M), Value_Names);
                     end if;
                  end loop;
               end if;
            else
               for J in 1 .. Exports.Constructor_Count (I) loop
                  Export (Exports.Constructor (I, J), Value_Names);
               end loop;
            end if;
         end;
         <<Next_Entry>>
      end loop;
   end Apply_Exports;

   ---------------
   -- Do_Import --
   ---------------

   procedure Do_Import
     (Context  : in out Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      Name     : String;
      Alias    : String;
      From_Dir : String;
      Import   : Leander.Syntax.Modules.Import_Declaration)
   is
      use type Leander.Environment.Reference;

      Imported : constant Leander.Environment.Reference :=
                   Context.Load_Module_By_Name (Name, From_Dir);

      Mode : constant Leander.Environment.Import_Visibility :=
               (if Import.Is_Qualified then Leander.Environment.No_Names
                elsif not Import.Has_Name_List
                then Leander.Environment.All_Names
                elsif Import.Is_Hiding
                then Leander.Environment.Except_Names
                else Leander.Environment.Only_Names);

      function Visible_Names
        (Space : Leander.Environment.Export_Space)
         return Leander.Names.Name_Array;
      function Sub_Names_Of (Name : String)
        return Leander.Names.Name_Array;
      function Wildcard_Constructors (From : Positive)
        return Leander.Names.Name_Array;

      -------------------
      -- Sub_Names_Of --
      -------------------

      function Sub_Names_Of (Name : String)
        return Leander.Names.Name_Array
      is
         Id : constant Leander.Core.Conid := Leander.Core.To_Conid (Name);
      begin
         --  What "(..)" stands for depends on what was named: a data
         --  type's constructors, or a class's methods.
         if Imported.Exists
           (Leander.Names.To_Leander_Name (Name),
            Leander.Environment.Type_Constructor)
         then
            declare
               use type Leander.Names.Name_Array;
               DT : constant Leander.Data_Types.Reference :=
                      Imported.Data_Type (Id);
               Constructors : Leander.Names.Name_Array
                                (1 .. DT.Constructor_Count);
            begin
               for J in Constructors'Range loop
                  Constructors (J) :=
                    Leander.Names.To_Leander_Name
                      (Leander.Core.To_String (DT.Constructor_Name (J)));
               end loop;
               return Constructors & DT.Labels;
            end;
         elsif Imported.Exists
           (Leander.Names.To_Leander_Name (Name),
            Leander.Environment.Class_Binding)
         then
            declare
               Methods : constant Leander.Core.Varid_Array :=
                           Imported.Get_Class (Id).Methods;
            begin
               return R : Leander.Names.Name_Array (Methods'Range) do
                  for J in R'Range loop
                     R (J) :=
                       Leander.Names.To_Leander_Name
                         (Leander.Core.To_String (Methods (J)));
                  end loop;
               end return;
            end;
         else
            return [];
         end if;
      end Sub_Names_Of;

      ---------------------------
      -- Wildcard_Constructors --
      ---------------------------

      function Wildcard_Constructors (From : Positive)
        return Leander.Names.Name_Array
      is
         use type Leander.Names.Name_Array;
      begin
         if From > Import.Wildcard_Count then
            return [];
         else
            return Sub_Names_Of (Import.Wildcard (From))
              & Wildcard_Constructors (From + 1);
         end if;
      end Wildcard_Constructors;

      -------------------
      -- Visible_Names --
      -------------------

      function Visible_Names
        (Space : Leander.Environment.Export_Space)
         return Leander.Names.Name_Array
      is
         use all type Leander.Environment.Export_Space;
         use type Leander.Names.Name_Array;
         Written : Leander.Names.Name_Array (1 .. Import.Name_Count);
         Count   : Natural := 0;
      begin
         for I in 1 .. Import.Name_Count loop
            declare
               Item    : constant String := Import.Name (I);
               Alone   : constant Boolean := not Import.Is_Subordinate (I);
               Capital : constant Boolean := Item (Item'First) in 'A' .. 'Z';

               --  A capitalised name alone is a type or a class, and
               --  everything else a value (Haskell 2010, section 5.3.1).
               --  Except that hiding C hides a data constructor C as well:
               --  "hiding (C)" could not name it any other way.
               In_Space : constant Boolean :=
                            (case Space is
                                when Type_Names  => Alone and then Capital,
                                when Value_Names =>
                                   not (Alone and then Capital)
                                   or else Import.Is_Hiding);
            begin
               if In_Space then
                  Count := Count + 1;
                  Written (Count) := Leander.Names.To_Leander_Name (Item);
               end if;
            end;
         end loop;

         --  "T(..)" asks for whatever constructors T turns out to have,
         --  which only the module being imported can say -- so it is
         --  expanded here rather than where it was written.
         if Space = Value_Names then
            return Written (1 .. Count) & Wildcard_Constructors (1);
         else
            return Written (1 .. Count);
         end if;
      end Visible_Names;

   begin
      if Imported = null then
         if Leander.Parser.Module_Is_Loading (Name) then
            Error ("import cycle: " & Name
                   & " is already being loaded");
         else
            Error ("could not find module " & Name);
         end if;
      elsif Imported = Env then
         Error ("module " & Name & " cannot import itself");
      else
         Env.Import
           (Imported, Mode,
            Types  => Visible_Names (Leander.Environment.Type_Names),
            Values => Visible_Names (Leander.Environment.Value_Names));
         Context.Scope.Add_Module (Alias, Imported);

      end if;
   end Do_Import;

   ------------------
   -- Parse_Module --
   ------------------

   function Parse_Module
     (Context  : in out Parse_Context'Class;
      Name     : String;
      From_Dir : String)
      return Leander.Environment.Reference
   is
      Exports    : Leander.Syntax.Modules.Export_List;
      Export_Loc : Leander.Source.Source_Location :=
                     Leander.Source.No_Location;
      Env        : constant Leander.Environment.Reference :=
                  (if Name = "Prelude"
                   then Leander.Environment.Prelude.Create
                   else Leander.Environment.New_Environment (Name));
      Enclosing  : constant String := Leander.Prelude_Names.Compiling;
      --  The module whose parse this one's is nested in, if any.
      Imports    : Import_Vectors.Vector;
      --  Its import declarations, for an image to replay.
   begin
      Leander.Prelude_Names.Set_Compiling (Name);
      Context.New_Environment (Env);

      --  A scope table per module, so that one module's aliases are not
      --  visible from another. Load_Module_By_Name saves and restores it
      --  alongside the environment, which is what makes a module loaded
      --  partway through another module's parse safe.
      Context.Set_Scope (Leander.Scopes.New_Scope (Name));

      if Tok = Tok_Left_Paren then
         Export_Loc := Current_Source_Location;
         Parse_Export_List (Exports);
      end if;

      Expect (Tok_Where,
              [Tok_Identifier, Tok_Data, Tok_Type, Tok_Newtype,
               Tok_Class, Tok_Instance]);

      --  The module's body is a block (Haskell 2010, section 5.1): its
      --  imports, then its declarations, separated by semicolons that
      --  are written or implied by layout. Parse_Declarations stops at
      --  its closing brace.
      Open_Block;

      declare
         Explicit_Prelude : Boolean := False;
      begin
         while Tok = Tok_Semi loop
            Scan;
         end loop;
         while Tok = Tok_Import loop
            Parse_Import (Context, Env, From_Dir, Explicit_Prelude,
                          Imports);
            if Tok = Tok_Semi then
               while Tok = Tok_Semi loop
                  Scan;
               end loop;
            elsif Tok not in Tok_Right_Brace | Tok_End_Of_File then
               Error ("expected ';' after an import");
               Skip_Item;
            end if;
         end loop;

         --  Every module but the Prelude imports it, implicitly unless it
         --  writes an import of the Prelude itself, which then says what
         --  it brings in (Haskell 2010, section 5.6.1; #163). Imports
         --  come before declarations, so its classes and constructors are
         --  still in place before any declaration is parsed.
         if Name /= "Prelude" and then not Explicit_Prelude then
            declare
               Implicit : Leander.Syntax.Modules.Import_Declaration;
            begin
               Implicit.Start_Import ("Prelude", Qualified => False);
               Do_Import (Context, Env, "Prelude", Alias => "Prelude",
                          From_Dir => "", Import => Implicit);
               Imports.Append (Implicit);
            end;
         end if;
      end;

      begin
         Declarations.Parse_Declarations (Context);
         Close_Block;

         Expect (Tok_End_Of_File, Tok_End_Of_File);

      exception
         when Parse_Error =>
            null;
      end;

      --  So does checking the type names that were not in scope where
      --  they were written: by now any declaration of them is in.
      Check_Deferred_Types (Context, Env);

      --  Applying Exports belongs here, after the declarations exist:
      --  "T(..)" cannot name its constructors, and "exports a name this
      --  module never declared" cannot be detected, any earlier.
      if Exports.Is_Present then
         Apply_Exports (Context, Env, Exports, Export_Loc);
      end if;

      Set_Module_Imports (Name, To_Array (Imports));
      Leander.Prelude_Names.Set_Compiling (Enclosing);
      return Env;
   exception
      when others =>
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         raise;
   end Parse_Module;

   ----------------
   -- Load_Image --
   ----------------

   function Load_Image
     (Context  : in out Parse_Context'Class;
      Name     : String;
      Source   : String;
      Image    : String;
      From_Dir : String)
      return Leander.Environment.Reference
   is
      use type Leander.Environment.Reference;
      use type Interfaces.Unsigned_64;
      Item          : Leander.Images.Contents;
      Errors_Before : constant Natural := Leander.Errors.Error_Count;
   begin
      Leander.Images.Read (Image, Item);
      if not Item.Is_Valid or else not Item.Is_For (Source) then
         return null;
      end if;

      declare
         Env     : constant Leander.Environment.Reference :=
                     (if Name = "Prelude"
                      then Leander.Environment.Prelude.Create
                      else Leander.Environment.New_Environment (Name));
         Imports : constant Leander.Images.Import_Array := Item.Imports;
      begin
         Context.New_Environment (Env);
         Context.Set_Scope (Leander.Scopes.New_Scope (Name));

         --  The imports are made as the source makes them, so that the
         --  module holds what it would have held, and so that they are
         --  loaded and can be checked against the image. A module that
         --  can't be loaded, or that reports anything, is for the source
         --  to report on, as it would have.
         for Import of Imports loop
            if Context.Load_Module_By_Name (Import.Module_Name, From_Dir)
                 = null
              or else Leander.Errors.Error_Count /= Errors_Before
            then
               return null;
            end if;
            Do_Import (Context, Env, Import.Module_Name, Import.Alias,
                       From_Dir, Import);
         end loop;

         if Leander.Errors.Error_Count /= Errors_Before
           or else Module_Hash (Source, Env) /= Item.Module_Hash
         then
            return null;
         end if;

         Item.Apply (Env);
         Set_Module_Imports (Name, Imports);
         return Env;
      end;
   exception
      when others =>
         return null;
   end Load_Image;

   --------------
   -- To_Array --
   --------------

   function To_Array
     (Imports : Import_Vectors.Vector)
      return Leander.Images.Import_Array
   is
   begin
      return Result : Leander.Images.Import_Array (1 .. Imports.Last_Index)
      do
         for I in Result'Range loop
            Result (I) := Imports (I);
         end loop;
      end return;
   end To_Array;

   -----------------------
   -- Parse_Export_List --
   -----------------------

   procedure Parse_Export_List
     (Exports : in out Leander.Syntax.Modules.Export_List)
   is
      procedure Parse_Entry;

      -----------------
      -- Parse_Entry --
      -----------------

      procedure Parse_Entry is
      begin
         if Tok = Tok_Module then
            --  "module M" (#162): what it stands for depends on the
            --  imports, so it is applied with the rest of the list.
            Scan;
            if At_Name then
               Exports.Add_Module_Export (Scan_Dotted_Name);
            else
               Error ("expected a module name");
            end if;
            return;
         end if;

         if not At_Name then
            Error ("expected an exported name");
            return;
         end if;

         declare
            Name : constant String := Scan_Identifier;
         begin
            if Tok /= Tok_Left_Paren then
               Exports.Add_Export (Name);
               return;
            end if;

            --  T(..) or T(Con, Con)
            Scan;

            if Tok = Tok_Dot_Dot then
               Scan;
               Exports.Add_Type_Export (Name, With_Constructors => True);
            else
               Exports.Add_Type_Export (Name, With_Constructors => False);
               while At_Name loop
                  Exports.Add_Constructor_Export (Name, Scan_Identifier);
                  exit when Tok /= Tok_Comma;
                  Scan;
               end loop;
            end if;

            if Tok = Tok_Right_Paren then
               Scan;
            else
               Error ("missing ')'");
            end if;
         end;
      end Parse_Entry;

   begin
      Exports.Start_Export_List;
      Scan;

      if Tok /= Tok_Right_Paren then
         loop
            Parse_Entry;
            exit when Tok /= Tok_Comma;
            Scan;
         end loop;
      end if;

      if Tok = Tok_Right_Paren then
         Scan;
      else
         Error ("missing ')' after the export list");
      end if;
   end Parse_Export_List;

   ------------------
   -- Parse_Import --
   ------------------

   procedure Parse_Import
     (Context  : in out Parse_Context'Class;
      Env      : Leander.Environment.Reference;
      From_Dir : String;
      Prelude  : in out Boolean;
      Imports  : in out Import_Vectors.Vector)
   is
      Import    : Leander.Syntax.Modules.Import_Declaration;
      Qualified : Boolean := False;
   begin
      Scan;

      if At_Soft_Keyword ("qualified", Tok_Identifier) then
         Qualified := True;
         Scan;
      end if;

      if not At_Name then
         Error ("expected a module name");
         Skip_Item;
         return;
      end if;

      Import.Start_Import (Scan_Dotted_Name, Qualified);

      if At_Soft_Keyword ("as", Tok_Identifier) then
         Scan;
         Import.Set_Alias (Scan_Dotted_Name);
      end if;

      if At_Soft_Keyword ("hiding", Tok_Left_Paren) then
         Scan;
         Import.Start_Name_List (Hiding => True);
         Scan;
      elsif Tok = Tok_Left_Paren then
         Import.Start_Name_List (Hiding => False);
         Scan;
      end if;

      if Import.Has_Name_List then
         if Tok /= Tok_Right_Paren then
            loop
               if not At_Name then
                  Error ("expected an imported name");
                  exit;
               end if;

               Import.Add_Name (Scan_Identifier);

               --  T(..) and T(Con, Con) select constructors alongside the
               --  type; the names themselves are what the scope table will
               --  want, so flatten them into the same list.
               if Tok = Tok_Left_Paren then
                  Scan;
                  if Tok = Tok_Dot_Dot then
                     Import.Add_Wildcard_Name
                       (Import.Name (Import.Name_Count));
                     Scan;
                  else
                     while At_Name loop
                        Import.Add_Name
                          (Scan_Identifier, Subordinate => True);
                        exit when Tok /= Tok_Comma;
                        Scan;
                     end loop;
                  end if;

                  if Tok = Tok_Right_Paren then
                     Scan;
                  else
                     Error ("missing ')'");
                  end if;
               end if;

               exit when Tok /= Tok_Comma;
               Scan;
            end loop;
         end if;

         if Tok = Tok_Right_Paren then
            Scan;
         else
            Error ("missing ')' after the import list");
         end if;
      end if;

      if Import.Module_Name = "Prelude" then
         Prelude := True;
      end if;

      Do_Import (Context, Env, Import.Module_Name, Import.Alias,
                 From_Dir, Import);
      Imports.Append (Import);
   end Parse_Import;

   ------------------------
   -- Scan_Module_Header --
   ------------------------

   function Scan_Module_Header return String is
   begin
      Expect (Tok_Module, [Tok_Identifier]);

      if Tok = Tok_Identifier
        and then Is_Alphanumeric_Identifier (Tok_Text)
      then
         return Scan_Dotted_Name;
      else
         Error ("expected module name");
         return "";
      end if;
   end Scan_Module_Header;

end Leander.Parser.Modules;
