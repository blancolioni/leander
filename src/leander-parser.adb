with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Directories;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;

with Leander.Errors;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;
with Leander.Parser.Tokens;            use Leander.Parser.Tokens;

with Leander.Parser.Expressions;
with Leander.Parser.Types;
with Leander.Syntax.Types;
with Leander.Parser.Modules;

with Leander.Resources;
with Leander.Source_Records;
with Leander.Sources;

package body Leander.Parser is

   use type Leander.Environment.Reference;

   function Is_Alphanumeric_Identifier (Name : String) return Boolean
   is (Ada.Characters.Handling.Is_Letter (Name (Name'First))
       or else Name (Name'First) in '_' | '#');

   function Is_Symbolic_Identifier (Name : String) return Boolean
   is (not Is_Alphanumeric_Identifier (Name));

   function Is_Constructor (Name : String) return Boolean
   is (Name (Name'First) in 'A' .. 'Z'
       or else Name (Name'First) = ':');

   package Module_Name_Sets is
     new Ada.Containers.Indefinite_Hashed_Sets
       (Element_Type        => String,
        Hash                => Ada.Strings.Hash,
        Equivalent_Elements => "=");

   type Loaded_Module (Path_Length, Record_Length : Natural) is
      record
         Env      : Leander.Environment.Reference;
         Path     : String (1 .. Path_Length);
         --  The full name of the source Env was loaded from, if known.
         Identity : String (1 .. Record_Length);
         --  That source's record when it was loaded.
         Image    : Ada.Strings.Unbounded.Unbounded_String;
         --  The image Env was built from, or "" if it was compiled.
         Hash     : Interfaces.Unsigned_64 := 0;
         Hashed   : Boolean := False;
         --  Module_Hash for Env, once it has been asked for.
         Scope    : Leander.Scopes.Reference;
         --  The scope table Env was parsed with, for what is parsed in
         --  Env later (#221).
      end record;

   package Module_Import_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Leander.Images.Import_Array,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=",
        "="             => Leander.Images."=");

   Module_Import_Map : Module_Import_Maps.Map;
   --  Each module's import declarations, as it was last loaded.

   function Imported_Hash
     (Env : Leander.Environment.Reference)
      return Interfaces.Unsigned_64;
   --  Module_Hash for Env, an imported module, kept with it once worked
   --  out. 0 for a module that is not the loaded one of its name.

   package Loaded_Module_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Loaded_Module,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   package Module_Path_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => String,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   Loaded_Module_Map : Loaded_Module_Maps.Map;
   --  Keyed by dotted module name, as read from a module's own header.
   --  This is the authoritative "already loaded" answer: a module is
   --  loaded once however many files or import declarations name it, for
   --  as long as it is current (see Current_Module).

   Loaded_Path_Map   : Module_Path_Maps.Map;
   --  Full source path to module name, so that loading the same file
   --  twice does not have to reopen it just to read its header. A miss
   --  here is only ever a cost, never an error: the name map above still
   --  catches it.

   Known_Modules     : Module_Name_Sets.Set;
   --  Every module name ever in Loaded_Module_Map. One that has left it,
   --  because its load failed or it went out of date, can no longer be
   --  current for a module that imported it.

   function Identity_Of (Full : String) return String;
   --  Full's source record, or "" if it can't be read.

   function Is_Current (Item : Loaded_Module) return Boolean;
   --  Item's source is as it was when Item was loaded, and every module
   --  it imported is still the current one of that name.

   function Current_Module
     (Name : String)
      return Leander.Environment.Reference;
   --  The loaded module Name, or null if there is none or it is out of
   --  date. An out-of-date module is forgotten, so that it is loaded
   --  again; a handle that has it keeps it (#194).

   procedure Remember
     (Name     : String;
      Env      : Leander.Environment.Reference;
      Scope    : Leander.Scopes.Reference;
      Full     : String;
      Identity : String;
      Image    : String := "");

   function Scope_Of
     (Env : Leander.Environment.Reference)
      return Leander.Scopes.Reference;
   --  The scope table the loaded module Env was parsed with, or null when
   --  Env is not the current module of its name.

   Loading_Modules   : Module_Name_Sets.Set;
   --  Modules whose parse is in progress, so that a cycle is a diagnostic
   --  rather than a recursion down to the lexer's open-file limit.

   Include_Path_List : String_Vectors.Vector;

   function Module_Source_Name (Name : String) return String;
   --  "Data.List" -> "Data/List.hs"

   function Join (Directory, Relative : String) return String
   is (if Directory = "" then Relative
       elsif Directory (Directory'Last) in '/' | '\'
       then Directory & Relative
       else Directory & '/' & Relative);


   ------------------
   -- Add_Fixity --
   ------------------

   procedure Add_Fixity
     (Key           : String;
      Module        : String;
      Associativity : Natural;
      Priority      : Natural)
   is
   begin
      Leander.Parser.Expressions.Set_Fixity
        (Key, Module,
         Leander.Parser.Expressions.Associativity_Type'Val (Associativity),
         Leander.Parser.Expressions.Priority_Range (Priority));
   end Add_Fixity;

   -----------------------
   -- Operator_Priority --
   -----------------------

   function Operator_Priority
     (Context  : Parse_Context'Class;
      Operator : String)
      return Natural
   is (Leander.Parser.Expressions.Priority_Of (Context, Operator));

   ------------------
   -- All_Fixities --
   ------------------

   function All_Fixities return Fixity_Entry_Array is
      Info : constant Leander.Parser.Expressions.Fixity_Info_Array :=
               Leander.Parser.Expressions.All_Fixities;
   begin
      return
        [for E of Info =>
           Fixity_Entry'
             (Operator      => E.Operator,
              Module        => E.Module,
              Associativity =>
                Leander.Parser.Expressions.Associativity_Type'Pos
                  (E.Associativity),
              Priority      => Natural (E.Priority))];
   end All_Fixities;

   --------------------
   -- At_Constructor --
   --------------------

   function At_Constructor return Boolean is
   begin
      if At_Identifier then
         declare
            Name : constant String := Get_Identifier;
         begin
            return Name (Name'First) in 'A' .. 'Z'
              or else Name (Name'First) = ':';
         end;
      else
         return False;
      end if;
   end At_Constructor;

   -------------
   -- At_Name --
   -------------

   function At_Name return Boolean is
   begin
      if Tok = Tok_Identifier then
         return Is_Alphanumeric_Identifier (Tok_Text);
      elsif Tok = Tok_Left_Paren
        and then Next_Tok (1) = Tok_Identifier
        and then Next_Tok (2) = Tok_Right_Paren
      then
         return Is_Symbolic_Identifier (Tok_Text (1));
      else
         return False;
      end if;
   end At_Name;

   ---------------------------
   -- At_Qualified_Operator --
   ---------------------------

   function Qualified_Operator_Length return Natural;
   --  How many tokens from the current one make up a qualified operator,
   --  backticks included, or 0 if they make up none.

   function At_Qualified_Operator return Boolean
   is (Qualified_Operator_Length > 0);

   -------------------------------
   -- Qualified_Operator_Length --
   -------------------------------

   function Qualified_Operator_Length return Natural is
      Ticked : constant Boolean := Tok = Tok_Back_Tick;
      I      : Natural := (if Ticked then 1 else 0);

      function Text (Ahead : Natural) return String
      is (Tok_Text (Ahead => Ahead));

      function Adjacent (Ahead : Natural) return Boolean
      is (Next_Tok (Ahead) = Tok_Identifier
          and then Tok_Line (Ahead) = Tok_Line (Ahead - 1)
          and then Tok_Column (Ahead)
                     = Tok_Column (Ahead - 1) + Text (Ahead - 1)'Length);
      --  Whether the identifier Ahead places on follows the token before
      --  it with no space between them.

      function Is_Module_Component (Ahead : Natural) return Boolean
      is ((if Ahead = 0 then Tok else Next_Tok (Ahead)) = Tok_Identifier
          and then Text (Ahead) /= ""
          and then Text (Ahead) (Text (Ahead)'First) in 'A' .. 'Z');

   begin
      if not Is_Module_Component (I) then
         return 0;
      end if;

      loop
         --  The token at I is a module name component, and an adjacent
         --  identifier after it continues the name.
         exit when not Adjacent (I + 1);

         declare
            Run : constant String := Text (I + 1);
         begin
            if Run = "." then
               exit when not Adjacent (I + 2);
               if Is_Module_Component (I + 2) then
                  I := I + 2;
               elsif Ticked
                 and then Is_Alphanumeric_Identifier (Text (I + 2))
               then
                  --  `M.f`: a qualified variable in backticks.
                  return (if Next_Tok (I + 3) = Tok_Back_Tick
                          then I + 4 else 0);
               else
                  return 0;
               end if;
            elsif not Ticked
              and then Run'Length > 1
              and then Run (Run'First) = '.'
              and then Run (Run'First + 1) /= '.'
              and then Is_Symbolic_Identifier (Run)
            then
               --  "M.+": the lexer groups the dot with the operator.
               return I + 2;
            else
               return 0;
            end if;
         end;

         --  `M.C`: a qualified constructor in backticks.
         if Ticked and then Next_Tok (I + 1) = Tok_Back_Tick then
            return I + 2;
         end if;
      end loop;

      return 0;
   end Qualified_Operator_Length;

   -----------------
   -- At_Operator --
   -----------------

   function At_Operator return Boolean is
   begin
      if Tok = Tok_Identifier then
         return Is_Symbolic_Identifier (Tok_Text);
      elsif Tok = Tok_Back_Tick
        and then Next_Tok (1) = Tok_Identifier
        and then Next_Tok (2) = Tok_Back_Tick
      then
         return Is_Alphanumeric_Identifier (Tok_Text (1));
      else
         return False;
      end if;
   end At_Operator;

   -----------------
   -- At_Variable --
   -----------------

   function At_Variable return Boolean is
   begin
      return At_Identifier and then not At_Constructor;
   end At_Variable;

   -----------------------------
   -- Current_Source_Location --
   -----------------------------

   function Current_Source_Location return Leander.Source.Source_Location is
   begin
      --  The end-of-file token has column 0; see Leander.Parser.Lexer.
      return Leander.Source.Create_Location
        (Tok_File_Name, Tok_Line, Positive'Max (Tok_Column, 1));
   end Current_Source_Location;

   --------------------
   -- Get_Identifier --
   --------------------

   function Get_Identifier return String is
   begin
      if Tok = Tok_Identifier then
         return Tok_Text;
      else
         return Tok_Text (1);
      end if;
   end Get_Identifier;

   ----------------------
   -- Add_Include_Path --
   ----------------------

   procedure Add_Include_Path (Dir : String) is
   begin
      Include_Path_List.Append (Dir);
   end Add_Include_Path;

   -------------------
   -- Operator_Part --
   -------------------

   function Operator_Part (Name : String) return String is
      Start : Positive := Name'First;
   begin
      while Start <= Name'Last and then Name (Start) in 'A' .. 'Z' loop
         for I in Start .. Name'Last loop
            if Name (I) = '.' then
               Start := I + 1;
               exit;
            elsif I = Name'Last then
               return Name;
            end if;
         end loop;
      end loop;
      return Name (Start .. Name'Last);
   end Operator_Part;

   -----------------------------
   -- Scan_Qualified_Operator --
   -----------------------------

   function Scan_Qualified_Operator return String is
      use Ada.Strings.Unbounded;
      Length : constant Natural := Qualified_Operator_Length;
      Result : Unbounded_String;
   begin
      for I in 0 .. Length - 1 loop
         if (if I = 0 then Tok else Next_Tok (I)) /= Tok_Back_Tick then
            Append (Result, Tok_Text (Ahead => I));
         end if;
      end loop;
      for I in 1 .. Length loop
         Scan;
      end loop;
      return To_String (Result);
   end Scan_Qualified_Operator;

   -------------------------
   -- Last_Name_Component --
   -------------------------

   function Last_Name_Component (Name : String) return String is
      Dot : constant Natural :=
              Ada.Strings.Fixed.Index (Name, ".", Ada.Strings.Backward);
   begin
      return (if Dot = 0 then Name else Name (Dot + 1 .. Name'Last));
   end Last_Name_Component;

   -----------------
   -- Load_Module --
   -----------------

   --------------------
   -- Current_Module --
   --------------------

   function Current_Module
     (Name : String)
      return Leander.Environment.Reference
   is
   begin
      if not Loaded_Module_Map.Contains (Name) then
         return null;
      elsif Is_Current (Loaded_Module_Map (Name)) then
         return Loaded_Module_Map (Name).Env;
      else
         Loaded_Module_Map.Delete (Name);
         return null;
      end if;
   end Current_Module;

   -----------------
   -- Identity_Of --
   -----------------

   function Identity_Of (Full : String) return String is
   begin
      --  Read inside the body, so that the handler below sees a source
      --  that has gone: one raised while elaborating the declarations
      --  would pass it by.
      declare
         Bytes : constant Ada.Streams.Stream_Element_Array :=
                   Leander.Source_Records.Source_Record (Full);
         Index : Natural := 0;
      begin
         return Result : String (1 .. Bytes'Length) do
            for B of Bytes loop
               Index := Index + 1;
               Result (Index) := Character'Val (B);
            end loop;
         end return;
      end;
   exception
      when others =>
         return "";
   end Identity_Of;

   ----------------
   -- Is_Current --
   ----------------

   function Is_Current (Item : Loaded_Module) return Boolean is
   begin
      if Item.Path /= ""
        and then (Item.Identity = ""
                  or else Identity_Of (Item.Path) /= Item.Identity)
      then
         return False;
      end if;

      for Import of Item.Env.Imported loop
         declare
            Name : constant String := Import.Name;
         begin
            if Known_Modules.Contains (Name)
              and then (not Loaded_Module_Map.Contains (Name)
                        or else Loaded_Module_Map (Name).Env /= Import
                        or else not Is_Current (Loaded_Module_Map (Name)))
            then
               return False;
            end if;
         end;
      end loop;
      return True;
   end Is_Current;

   --------------
   -- Remember --
   --------------

   procedure Remember
     (Name     : String;
      Env      : Leander.Environment.Reference;
      Scope    : Leander.Scopes.Reference;
      Full     : String;
      Identity : String;
      Image    : String := "")
   is
   begin
      Loaded_Module_Map.Include
        (Name,
         (Path_Length   => Full'Length,
          Record_Length => Identity'Length,
          Env           => Env,
          Path          => Full,
          Identity      => Identity,
          Image         =>
            Ada.Strings.Unbounded.To_Unbounded_String (Image),
          Hash          => 0,
          Hashed        => False,
          Scope         => Scope));
      Known_Modules.Include (Name);
      if Full /= "" then
         Loaded_Path_Map.Include (Full, Name);
      end if;
   end Remember;

   function Load_Module
     (Context     : in out Parse_Context'Class;
      Path        : String;
      From_Source : Boolean := False)
      return Leander.Environment.Reference
   is
      --  Keyed and opened by full name, so that the same file reached by
      --  two relative paths is still one module. A supplied source's path
      --  is its full name (#280).
      Full : constant String := Leander.Sources.Full_Name (Path);
      Name : Ada.Strings.Unbounded.Unbounded_String;
      Env  : Leander.Environment.Reference;
      Errors_Before : constant Natural := Leander.Errors.Error_Count;

      function Acceptable
        (Loaded : Leander.Environment.Reference)
         return Boolean
      is (Loaded /= null
          and then (not From_Source or else Image_Of (Loaded) = ""));
      --  A loaded module will do, unless it has to be compiled and was
      --  built from its image instead.

   begin
      if Loaded_Path_Map.Contains (Full) then
         Env := Current_Module (Loaded_Path_Map (Full));
         if Acceptable (Env) then
            return Env;
         end if;
      end if;

      Open (Full);

      begin
         Name :=
           Ada.Strings.Unbounded.To_Unbounded_String
             (Leander.Parser.Modules.Scan_Module_Header);
      exception
         when others =>
            Close;
            raise;
      end;

      declare
         use Ada.Strings.Unbounded;
         Module   : constant String := To_String (Name);
         Base     : constant String := Leander.Sources.Base_Name (Path);
         Identity : constant String := Identity_Of (Full);
         Beside   : constant String :=
                      (if Leander.Sources.Is_Supplied_Path (Full) then ""
                       else Leander.Images.Image_Path (Full));
         --  A supplied source is in no directory, so it has no image
         --  beside it, only the image cache's.
         From_Dir : constant String :=
                      Leander.Sources.Containing_Directory (Full);
         Image    : Ada.Strings.Unbounded.Unbounded_String;
         --  The image Env was built from, if it was.
         From_Image : Boolean := False;
      begin
         if Module = "" then
            Close;
            return null;
         end if;

         --  The header is what names the module, but a file claiming a
         --  name its own file name contradicts would poison the cache for
         --  anything later importing either name, so say so.
         if Last_Name_Component (Module) /= Base then
            Error ("module " & Module & " should be in a file named "
                   & Last_Name_Component (Module) & ".hs");
         end if;

         Env := Current_Module (Module);
         if Acceptable (Env) then
            Close;
            Loaded_Path_Map.Include (Full, Module);
            return Env;
         end if;
         Env := null;

         if Loading_Modules.Contains (Module) then
            Error ("module " & Module & " is part of an import cycle");
            Close;
            return null;
         end if;

         Loading_Modules.Include (Module);

         --  Parse_Module imports the Prelude and then whatever the module's
         --  own import declarations name, all with this file's lexer frame
         --  already open. That nesting is safe: the lexer keeps its token
         --  state per open file.
         begin
            --  The image beside the source first, as an installed module
            --  has, then the image cache's (rose#1571).
            if not From_Source then
               if Beside /= "" then
                  Env := Leander.Parser.Modules.Load_Image
                    (Context, Module, Full, Beside, From_Dir => From_Dir);
               end if;
               if Env /= null then
                  Image := To_Unbounded_String (Beside);
               else
                  declare
                     Cached : constant String :=
                                Leander.Images.Cached_Image_Path
                                  (Module, Full);
                  begin
                     if Cached /= ""
                       and then Ada.Directories.Exists (Cached)
                     then
                        Env := Leander.Parser.Modules.Load_Image
                          (Context, Module, Full, Cached,
                           From_Dir => From_Dir);
                        if Env /= null then
                           Image := To_Unbounded_String (Cached);
                        end if;
                     end if;
                  end;
               end if;
               From_Image := Env /= null;
            end if;

            if not From_Image then
               Env := Leander.Parser.Modules.Parse_Module
                 (Context, Module, From_Dir => From_Dir);
            end if;
         exception
            when others =>
               --  Parse_Module absorbs Parse_Error itself, but anything it
               --  lets through would leak this lexer frame. Loading one
               --  module from inside another compounds that, so close the
               --  frame we opened before propagating.
               Loading_Modules.Exclude (Module);
               Close;
               raise;
         end;

         Loading_Modules.Exclude (Module);
         Remember (Module, Env, Context.Scope, Full, Identity,
                   Image => To_String (Image));
         Close;

         --  A module built from its image has nothing to elaborate: its
         --  bindings were compiled when the image was written.
         if not From_Image then
            Env.Elaborate;
         end if;

         --  A module that failed, or that imports one that failed, is not
         --  kept: loading it again compiles it again, and reports again,
         --  rather than return the broken module as if it had loaded
         --  (#194).
         if Leander.Errors.Error_Count /= Errors_Before then
            Loaded_Module_Map.Delete (Module);
            Loaded_Path_Map.Delete (Full);
         end if;
         return Env;
      end;
   end Load_Module;

   -------------------------
   -- Load_Module_By_Name --
   -------------------------

   function Load_Module_By_Name
     (Context  : in out Parse_Context'Class;
      Name     : String;
      From_Dir : String)
      return Leander.Environment.Reference
   is
      --  Parse_Module points the context at whatever module it is
      --  building, so a load started from inside a parse would otherwise
      --  leave the importer parsing against the imported module's
      --  environment.
      Saved       : constant Leander.Environment.Reference := Context.Env;
      Saved_Scope : constant Leander.Scopes.Reference := Context.Scope;
   begin
      declare
         Env : constant Leander.Environment.Reference :=
                 Current_Module (Name);
      begin
         if Env /= null then
            return Env;
         end if;
      end;

      if Loading_Modules.Contains (Name) then
         return null;
      end if;

      declare
         Path : constant String := Resolve_Module_Path (Name, From_Dir);
      begin
         if Path = "" then
            return null;
         end if;

         return Env : constant Leander.Environment.Reference :=
           Context.Load_Module (Path)
         do
            Context.Env := Saved;
            Context.Scope := Saved_Scope;
         end return;
      exception
         when others =>
            Context.Env := Saved;
            Context.Scope := Saved_Scope;
            raise;
      end;
   end Load_Module_By_Name;

   -----------------------
   -- Module_Is_Loading --
   -----------------------

   function Module_Is_Loading (Name : String) return Boolean
   is (Loading_Modules.Contains (Name));

   ------------------------
   -- Module_Source_Name --
   ------------------------

   function Module_Source_Name (Name : String) return String is
      Result : String := Name;
   begin
      for Ch of Result loop
         if Ch = '.' then
            Ch := '/';
         end if;
      end loop;
      return Result & ".hs";
   end Module_Source_Name;

   -------------------
   -- Forget_Module --
   -------------------

   procedure Forget_Module (Name : String) is
   begin
      Loaded_Module_Map.Exclude (Name);
   end Forget_Module;

   --------------
   -- Image_Of --
   --------------

   function Image_Of
     (Env : Leander.Environment.Reference)
      return String
   is
   begin
      if Env /= null
        and then Loaded_Module_Map.Contains (Env.Name)
        and then Loaded_Module_Map (Env.Name).Env = Env
      then
         return Ada.Strings.Unbounded.To_String
           (Loaded_Module_Map (Env.Name).Image);
      else
         return "";
      end if;
   end Image_Of;

   ---------------------
   -- Image_Of_Module --
   ---------------------

   function Image_Of_Module (Name : String) return String is
   begin
      if Loaded_Module_Map.Contains (Name) then
         return Ada.Strings.Unbounded.To_String
           (Loaded_Module_Map (Name).Image);
      else
         return "";
      end if;
   end Image_Of_Module;

   ------------------------------
   -- Iterate_Compiled_Modules --
   ------------------------------

   procedure Iterate_Compiled_Modules
     (Process : not null access procedure (Module, Source_Path : String))
   is
      package String_Vectors is
        new Ada.Containers.Indefinite_Vectors (Positive, String);
      Modules, Sources : String_Vectors.Vector;
   begin
      --  Collected first, as Process may load modules, which changes the
      --  map.
      for Position in Loaded_Module_Map.Iterate loop
         declare
            Item : constant Loaded_Module :=
                     Loaded_Module_Maps.Element (Position);
         begin
            if Item.Env /= null
              and then Item.Path /= ""
              and then Ada.Strings.Unbounded.Length (Item.Image) = 0
              and then Is_Current (Item)
            then
               Modules.Append (Loaded_Module_Maps.Key (Position));
               Sources.Append (Item.Path);
            end if;
         end;
      end loop;

      for Index in 1 .. Modules.Last_Index loop
         Process (Modules (Index), Sources (Index));
      end loop;
   end Iterate_Compiled_Modules;

   -------------------
   -- Imported_Hash --
   -------------------

   function Imported_Hash
     (Env : Leander.Environment.Reference)
      return Interfaces.Unsigned_64
   is
      Name : constant String := Env.Name;
   begin
      if not Loaded_Module_Map.Contains (Name)
        or else Loaded_Module_Map (Name).Env /= Env
        or else Loaded_Module_Map (Name).Path = ""
      then
         return 0;
      end if;

      if not Loaded_Module_Map (Name).Hashed then
         declare
            Hash : constant Interfaces.Unsigned_64 :=
                     Module_Hash (Loaded_Module_Map (Name).Path, Env);
            Item : constant Loaded_Module_Maps.Reference_Type :=
                     Loaded_Module_Map.Reference (Name);
         begin
            Item.Hash := Hash;
            Item.Hashed := True;
         end;
      end if;
      return Loaded_Module_Map (Name).Hash;
   end Imported_Hash;

   -----------------
   -- Module_Hash --
   -----------------

   function Module_Hash
     (Source_Path : String;
      Env         : Leander.Environment.Reference)
      return Interfaces.Unsigned_64
   is
      use Leander.Source_Records;
      Result : Digest :=
                 Add (Empty_Digest, Content_Record (Source_Path));
   begin
      for Import of Env.Imported loop
         Result := Add (Result, Import.Name);
         Result :=
           Add (Result, Interfaces.Unsigned_64'Image (Imported_Hash (Import)));
      end loop;
      return Result;
   end Module_Hash;

   --------------------
   -- Module_Imports --
   --------------------

   function Module_Imports
     (Name : String)
      return Leander.Images.Import_Array
   is
   begin
      if Module_Import_Map.Contains (Name) then
         return Module_Import_Map (Name);
      else
         return [];
      end if;
   end Module_Imports;

   ------------------------
   -- Set_Module_Imports --
   ------------------------

   procedure Set_Module_Imports
     (Name    : String;
      Imports : Leander.Images.Import_Array)
   is
   begin
      Module_Import_Map.Include (Name, Imports);
   end Set_Module_Imports;

   -------------------------
   -- Resolve_Module_Path --
   -------------------------

   function Resolve_Module_Path
     (Name     : String;
      From_Dir : String)
      return String
   is
      Relative : constant String := Module_Source_Name (Name);

      function Try (Directory : String) return String;

      ---------
      -- Try --
      ---------

      function Try (Directory : String) return String is
         Path : constant String := Join (Directory, Relative);
      begin
         if Ada.Directories.Exists (Path)
           and then Ada.Directories."="
                      (Ada.Directories.Kind (Path),
                       Ada.Directories.Ordinary_File)
         then
            return Ada.Directories.Full_Name (Path);
         else
            return "";
         end if;
      exception
         when others =>
            --  A directory that does not exist, or a name this platform
            --  will not even form, is just a miss.
            return "";
      end Try;

   begin
      --  A supplied source first, wherever the importer is (#280).
      if Leander.Sources.Is_Supplied (Name) then
         return Leander.Sources.Supplied_Path (Name);
      end if;

      if From_Dir /= "" then
         declare
            Found : constant String := Try (From_Dir);
         begin
            if Found /= "" then
               return Found;
            end if;
         end;
      end if;

      for Directory of Include_Path_List loop
         declare
            Found : constant String := Try (Directory);
         begin
            if Found /= "" then
               return Found;
            end if;
         end;
      end loop;

      return Try (Leander.Resources.Resource_Path & "modules");
   end Resolve_Module_Path;

   ---------------------
   -- New_Environment --
   ---------------------

   procedure New_Environment
     (This : in out Parse_Context'Class;
      Env  : Leander.Environment.Reference)
   is
   begin
      This.Env := Env;
   end New_Environment;

   ------------------
   -- Enter_Module --
   ------------------

   procedure Enter_Module
     (This : in out Parse_Context'Class;
      Env  : Leander.Environment.Reference)
   is
   begin
      This.Env := Env;
      This.Scope := Scope_Of (Env);
   end Enter_Module;

   ----------------------
   -- Parse_Expression --
   ----------------------

   function Parse_Expression
     (Context : Parse_Context'Class;
      Expr    : String)
      return Leander.Syntax.Expressions.Reference
   is
      Errors_Before : constant Natural := Leander.Errors.Error_Count;
      Result        : Leander.Syntax.Expressions.Reference;
      use type Leander.Syntax.Expressions.Reference;
   begin
      Open_String (Expr);
      begin
         Result := Leander.Parser.Expressions.Parse_Expression (Context);
      exception
         when Parse_Error =>
            --  Reported where it was found.
            Result := null;
         when others =>
            Close;
            raise;
      end;
      Close;

      --  An expression with an error in it is not compiled: what was
      --  parsed around the error, such as a wildcard standing in for an
      --  invalid pattern, is only there to let the parse go on (#237).
      if Result = null
        or else Leander.Errors.Error_Count /= Errors_Before
      then
         raise Leander.Compile_Error with "syntax error: " & Expr;
      end if;
      return Result;
   end Parse_Expression;

   ----------------
   -- Parse_Type --
   ----------------

   function Parse_Type
     (Context : Parse_Context'Class;
      Text    : String)
      return Leander.Core.Types.Reference
   is
      Errors_Before : constant Natural := Leander.Errors.Error_Count;
      Result        : Leander.Syntax.Types.Reference;
      use type Leander.Syntax.Types.Reference;
   begin
      Open_String (Text);
      begin
         Result := Leander.Parser.Types.Parse_Type_Expression (Context);
         if Tok /= Tok_End_Of_File then
            Error ("unexpected text after the type");
         end if;
      exception
         when Parse_Error =>
            --  Reported where it was found.
            Result := null;
         when others =>
            Close;
            raise;
      end;
      Close;

      if Result = null
        or else Leander.Errors.Error_Count /= Errors_Before
      then
         raise Leander.Compile_Error with "not a type: " & Text;
      end if;
      return Result.To_Core;
   end Parse_Type;

   -------------
   -- Resolve --
   -------------

   function Resolve
     (This     : Parse_Context'Class;
      Written  : String;
      Space    : Leander.Scopes.Name_Space;
      Location : Leander.Source.Source_Location)
      return String
   is
      use Ada.Strings.Unbounded;
      use type Leander.Scopes.Reference;
      Name    : Unbounded_String;
      Message : Unbounded_String;
   begin
      if This.Scope = null then
         return Written;
      end if;

      This.Scope.Resolve (Written, Space, Name, Message);

      if Message /= Null_Unbounded_String then
         Report (Location, To_String (Message));
      end if;

      return To_String (Name);
   end Resolve;

   ------------
   -- Report --
   ------------

   procedure Report
     (Location : Leander.Source.Source_Location;
      Message  : String)
   is
   begin
      Leander.Errors.Report
        (Leander.Source.Simple_File_Name (Location),
         Leander.Source.Line_Number (Location),
         Leander.Source.Column_Number (Location),
         Message);
   end Report;

   -------------------------
   -- Scan_Qualified_Name --
   -------------------------

   function Scan_Qualified_Name return String is
      use Ada.Strings.Unbounded;

      Result    : Unbounded_String;
      Line      : Natural;
      Next_Col  : Natural;
      Qualifier : Boolean;

      procedure Take_Component;
      function Adjacent return Boolean;

      --------------
      -- Adjacent --
      --------------

      function Adjacent return Boolean
      is (Tok = Tok_Identifier
          and then Tok_Line = Line
          and then Tok_Column = Next_Col);
      --  An identifier's text is exactly what was written, so its end is
      --  its column plus its length. Gating on Tok_Identifier is what
      --  keeps "[A..B]" safe: ".." lexes as Tok_Dot_Dot.

      --------------------
      -- Take_Component --
      --------------------

      procedure Take_Component is
      begin
         Append (Result, Tok_Text);
         Line := Tok_Line;
         Next_Col := Tok_Column + Tok_Text'Length;
         Scan;
      end Take_Component;

   begin
      Qualifier := Is_Constructor (Tok_Text);
      Take_Component;

      while Qualifier and then Adjacent loop
         declare
            Run : constant String := Tok_Text;
         begin
            exit when Run (Run'First) /= '.';

            if Run'Length > 1 then
               --  The lexer groups a run of symbolic characters together,
               --  so "S.+" arrives as "S" then ".+" -- one token holding
               --  both the dot and the operator it qualifies. A run
               --  starting ".." is Tok_Dot_Dot's shape and never a name.
               exit when Run (Run'First + 1) = '.';
               Append (Result, Run);
               Scan;
               exit;
            end if;

            Line := Tok_Line;
            Next_Col := Tok_Column + 1;
            Scan;

            if not Adjacent then
               --  The dot is consumed and the lexer cannot push a token
               --  back, so there is nothing to do but report it.
               Error ("expected a name after '.'");
               exit;
            end if;

            Append (Result, ".");
            Qualifier := Is_Constructor (Tok_Text);
            Take_Component;
         end;
      end loop;

      return To_String (Result);
   end Scan_Qualified_Name;

   --------------
   -- Scope_Of --
   --------------

   function Scope_Of
     (Env : Leander.Environment.Reference)
      return Leander.Scopes.Reference
   is
   begin
      if Env = null or else not Loaded_Module_Map.Contains (Env.Name) then
         return null;
      end if;

      declare
         Item : constant Loaded_Module := Loaded_Module_Map (Env.Name);
      begin
         return (if Item.Env = Env then Item.Scope else null);
      end;
   end Scope_Of;

   ---------------
   -- Set_Scope --
   ---------------

   procedure Set_Scope
     (This  : in out Parse_Context'Class;
      Scope : Leander.Scopes.Reference)
   is
   begin
      This.Scope := Scope;
   end Set_Scope;

   -----------------------
   -- Tok_Is_Identifier --
   -----------------------

   function Tok_Is_Identifier return Boolean
   is (Tok = Tok_Identifier);

   ----------------------
   -- Scan_Dotted_Name --
   ----------------------

   function Scan_Dotted_Name return String is
      use Ada.Strings.Unbounded;
      Result   : Unbounded_String;
      Line     : Natural;
      Next_Col : Natural;
   begin
      loop
         Line := Tok_Line;
         Next_Col := Tok_Column + Tok_Text'Length;
         Append (Result, Tok_Text);
         Scan;

         --  The lexer hands back "." as an ordinary symbolic identifier,
         --  so adjacency is the only thing that distinguishes a qualified
         --  name from a composition, and a token ends at its column plus
         --  the length of its text.
         exit when Tok /= Tok_Identifier
           or else Tok_Text /= "."
           or else Tok_Line /= Line
           or else Tok_Column /= Next_Col;

         Next_Col := Next_Col + 1;
         Scan;

         if Tok /= Tok_Identifier
           or else Tok_Line /= Line
           or else Tok_Column /= Next_Col
         then
            --  The dot is already consumed and the lexer cannot push a
            --  token back, so there is nothing to do but report it.
            Error ("expected a module name component after '.'");
            exit;
         end if;

         Append (Result, ".");
      end loop;

      return To_String (Result);
   end Scan_Dotted_Name;

   ---------------------
   -- Scan_Identifier --
   ---------------------

   function Scan_Identifier return String is
      Name : constant String :=
        (if Tok = Tok_Identifier
         then Tok_Text
         else Tok_Text (1));
   begin
      if Tok = Tok_Identifier then
         Scan;
      else
         Scan;
         Scan;
         Scan;
      end if;
      return Name;
   end Scan_Identifier;

end Leander.Parser;
