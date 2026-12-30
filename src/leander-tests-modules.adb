with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Leander.Calculus;
with Leander.Environment;
with Leander.Names;
with Leander.Parser;

package body Leander.Tests.Modules is

   Fixture_Dir : constant String :=
                   "./share/leander/tests/integration/modules";

   procedure Test_Repeated_Import;
   procedure Test_Resolution;
   procedure Test_Load_By_Name;
   procedure Test_Value_Names;
   procedure Test_Prelude_Exports;
   procedure Test_Export_Spaces;

   function Ends_With (Value, Suffix : String) return Boolean
   is (Value'Length >= Suffix'Length
       and then Value (Value'Last - Suffix'Length + 1 .. Value'Last)
                  = Suffix);

   function Normalized (Path : String) return String;
   --  Full_Name hands back platform separators; the tests only care which
   --  file was found.

   ---------------
   -- Normalized --
   ---------------

   function Normalized (Path : String) return String is
      Result : String := Path;
   begin
      for Ch of Result loop
         if Ch = '\' then
            Ch := '/';
         end if;
      end loop;
      return Result;
   end Normalized;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
   begin
      Test_Repeated_Import;
      Test_Resolution;
      Test_Load_By_Name;
      Test_Value_Names;
      Test_Prelude_Exports;
      Test_Export_Spaces;
   end Run_Tests;

   ------------------------
   -- Test_Load_By_Name --
   ------------------------

   procedure Test_Load_By_Name is
      use type Leander.Environment.Reference;
      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
      --  Whatever the context was pointing at before a load has to be
      --  what it points at afterwards. Note this is null here rather than
      --  Prelude: Prelude is already in the module cache by now, so the
      --  Load_Module above returned it without parsing, and only a parse
      --  sets the context environment.
      Before  : constant Leander.Environment.Reference :=
                  Context.Environment;
   begin
      Test ("module: the Prelude loads before anything else",
            Prelude /= null);

      declare
         Listed : constant Leander.Environment.Reference :=
                    Context.Load_Module_By_Name
                      ("Data.Tally", From_Dir => Fixture_Dir);
      begin
         Test ("module: a dotted module name loads from a subdirectory",
               Listed /= null
               and then Listed.Name = "Data.Tally");

         --  The name map, not the file name, is what says a module is
         --  already loaded: Tally.hs's base name is "Tally", so a second
         --  request has to match on "Data.Tally" to come back identical.
         Test ("module: loading the same module twice returns one "
               & "environment",
               Listed = Context.Load_Module_By_Name
                 ("Data.Tally", From_Dir => Fixture_Dir));
      end;

      Test ("module: an unknown module reports rather than raises",
            Context.Load_Module_By_Name
              ("No.Such.Module", From_Dir => Fixture_Dir) = null);

      Test ("module: a load that comes out of the cache leaves the "
            & "environment alone",
            Context.Environment = Before);

      --  Load_Module_By_Name is written to be callable mid-parse, which
      --  means leaving the caller's environment alone -- Parse_Module
      --  points the context at the module it is building, so without the
      --  restore an importer would carry on against the imported module.
      --  Fixture is loaded nowhere else, so this really does parse.
      Context.New_Environment (Prelude);
      declare
         Fixture : constant Leander.Environment.Reference :=
                     Context.Load_Module_By_Name
                       ("Fixture", From_Dir => Fixture_Dir);
      begin
         Test ("module: a module beside the importer is found",
               Fixture /= null);
         Test ("module: a parse started mid-parse restores the caller",
               Context.Environment = Prelude);
      end;
   exception
      when E : others =>
         Error ("module: loading by name",
                Ada.Exceptions.Exception_Message (E));
   end Test_Load_By_Name;

   ---------------------------
   -- Test_Repeated_Import --
   ---------------------------

   procedure Test_Repeated_Import is
      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
      A       : constant Leander.Environment.Reference :=
                  Leander.Environment.New_Environment ("A");
      B       : constant Leander.Environment.Reference :=
                  Leander.Environment.New_Environment ("B");
      M       : constant Leander.Environment.Reference :=
                  Leander.Environment.New_Environment ("M");
   begin
      --  The shape a module with two import declarations will have once
      --  issue #66 lands: Prelude is imported implicitly, then each named
      --  import brings a chain that already contains Prelude's links. The
      --  second one re-flattens those names into a map that already holds
      --  them, which is what Type_Env.Compose's duplicate guard exists for.
      A.Import (Prelude);
      B.Import (Prelude);

      M.Import (Prelude);
      M.Import (A);
      M.Import (B);

      Test ("import: a module may import two modules that share a Prelude",
            True);
   exception
      when E : others =>
         Error ("import: a module may import two modules that share a Prelude",
                Ada.Exceptions.Exception_Message (E));
   end Test_Repeated_Import;

   ---------------------
   -- Test_Resolution --
   ---------------------

   procedure Test_Resolution is
   begin
      Test ("module: a dotted name resolves to a subdirectory",
            Ends_With
              (Normalized
                 (Leander.Parser.Resolve_Module_Path
                    ("Data.Tally", From_Dir => Fixture_Dir)),
               "/modules/Data/Tally.hs"));

      Test ("module: the installed module directory is searched last",
            Ends_With
              (Normalized
                 (Leander.Parser.Resolve_Module_Path
                    ("Prelude", From_Dir => Fixture_Dir)),
               "/modules/Prelude.hs"));

      Test ("module: a module with no source file resolves to nothing",
            Leander.Parser.Resolve_Module_Path
              ("No.Such.Module", From_Dir => Fixture_Dir) = "");

      --  An include path is searched after the importing file's own
      --  directory but before the installed one, so a module that is
      --  nowhere else becomes findable with no From_Dir at all.
      Test ("module: an include path is not searched before it is added",
            Leander.Parser.Resolve_Module_Path
              ("Data.Tally", From_Dir => "") = "");

      Leander.Parser.Add_Include_Path (Fixture_Dir);

      Test ("module: an include path is searched when no directory is given",
            Ends_With
              (Normalized
                 (Leander.Parser.Resolve_Module_Path
                    ("Data.Tally", From_Dir => "")),
               "/modules/Data/Tally.hs"));
   exception
      when E : others =>
         Error ("module: resolution",
                Ada.Exceptions.Exception_Message (E));
   end Test_Resolution;

   -----------------------
   -- Test_Value_Names --
   -----------------------

   procedure Test_Value_Names is
      Context   : Leander.Parser.Parse_Context;
      Prelude   : constant Leander.Environment.Reference :=
                    Context.Load_Module
                      ("./share/leander/modules/Prelude.hs");
      Forced    : Leander.Calculus.Tree;
      Duplicate : Boolean := False;
   begin
      --  Value_Names unions the statically declared binders with whatever
      --  has been compiled into Values so far, and forcing a binding puts
      --  it in both. Dump_Module turns this list into an image's export
      --  set, where a repeat is at best a wasted entry.
      Forced := Prelude.Get_Bound_Calculus ("not");
      pragma Unreferenced (Forced);

      declare
         Names : constant Leander.Names.Name_Array := Prelude.Value_Names;
      begin
         for I in Names'Range loop
            for J in I + 1 .. Names'Last loop
               if Leander.Names.To_String (Names (I))
                 = Leander.Names.To_String (Names (J))
               then
                  Duplicate := True;
               end if;
            end loop;
         end loop;
      end;

      Test ("module: a forced binding is not named twice", not Duplicate);
   exception
      when E : others =>
         Error ("module: value names",
                Ada.Exceptions.Exception_Message (E));
   end Test_Value_Names;

   ---------------------------
   -- Test_Prelude_Exports --
   ---------------------------

   procedure Test_Prelude_Exports is
      use Ada.Strings.Unbounded;
      use all type Leander.Environment.Export_Space;

      --  The Prelude withholds these deliberately. Everything else it
      --  declares has to be in its export list, so that the list is
      --  verifiably "the whole API" rather than whatever someone
      --  remembered to add. Adding a name here is how to withhold
      --  something on purpose; the alternative is a list that quietly
      --  drifts out of date.
      Withheld : constant String :=
                   "|mcons"            --  sequence's fold helper
                   & "|small|zero"     --  arithmetic helpers
                   & "|showUnsignedInt|showSignedInt"  --  Show Int helpers
                   & "|showLitChar|showLitString|protectEsc"
                   & "|isDecDigit|asciiTab"  --  Show Char helpers
                   & "|bindIO|returnIO"  --  IO's Monad methods
                   & "|IOResult|IOSuccess|IOFailure|unIO"  --  IO's result
                   & "|ioFailure"        --  runIO, for an uncaught IOError
                   & "|divZeroError"     --  Integral Int's, for a zero divisor
                   & "|doubleConvergent"  --  Real Double's toRational
                   & "|doubleToRational"
                   & "|runIO"            --  the driver's, for main (#256)
                   & "|IOErrorKind|IOUserError|MkIOError"  --  abstract IOError
                   & "|IOEOFError|IONoSuchThing|IOPermission"
                   --  Handles, which System.IO has in the Report
                   & "|hPutChar|hGetCharMaybe|hClose|openFileMode"
                   & "|unsafeInterleaveIO|lazyRead"
                   & "|thenCmp"          --  tuple Ord helper
                   & "|ratioReduce"      --  Ratio instances; (%) in Data.Ratio
                   --  Read's lexer and readers; Data.Char's in the Report
                   & "|lexFracExp|lexExp|lexString|lexStringItem"
                   & "|lexLitChar|lexEscape|readLitChar|readEscape"
                   & "|asciiEscape|asciiCode|readDecimal|startsWith"
                   & "|isSpace|isAlpha|isAlphaNum"
                   & "|readToken|readSigned|readDec|readComponent"
                   & "|readFloat|doubleFromText"
                   & "|";

      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
      Missing : Unbounded_String;

      function Is_Withheld (Name : String) return Boolean
      is (Ada.Strings.Fixed.Index (Withheld, "|" & Name & "|") > 0);

      function Exported
        (Name  : String;
         Space : Leander.Environment.Export_Space)
         return Boolean
      is (Prelude.Is_Exported (Name, Space));

      function Exported (Name : String) return Boolean
      is (Exported (Name, Type_Names) or else Exported (Name, Value_Names));
      --  Declared_Names does not say which namespace a name is in.

   begin
      for N of Prelude.Declared_Names loop
         declare
            Item : constant String := Leander.Names.To_String (N);
         begin
            --  A #-prefixed name is an FFI symbol and is private by
            --  construction, never by listing.
            if Item'Length > 0
              and then Item (Item'First) /= '#'
              and then not Is_Withheld (Item)
              and then not Exported (Item)
            then
               Append (Missing, " " & Item);
            end if;
         end;
      end loop;

      if Missing = Null_Unbounded_String then
         Test ("prelude: every declaration it does not withhold is "
               & "exported", True);
      else
         Fail ("prelude: every declaration it does not withhold is "
               & "exported",
               "an export list covering all of them",
               "missing:" & To_String (Missing));
      end if;

      Test ("prelude: a withheld name really is withheld",
            not Exported ("mcons"));
      Test ("prelude: a primitive is never exported",
            not Exported ("#primIntAdd"));
      Test ("prelude: built-in syntax is always exported",
            Exported (":", Value_Names)
            and then Exported ("[]", Value_Names));

      --  Types and values are exported separately (#140).
      Test ("prelude: Maybe(..) exports the type and its constructors",
            Exported ("Maybe", Type_Names)
            and then Exported ("Just", Value_Names)
            and then not Exported ("Maybe", Value_Names));
      Test ("prelude: a type exported alone is a type",
            Exported ("IOError", Type_Names));
      Test ("prelude: a type exported alone is not a value",
            not Exported ("IOError", Value_Names));

      --  Names differ by case alone: ioError is exported, and that
      --  says nothing about a value IOError.
      Test ("prelude: export names are case-sensitive",
            Exported ("ioError", Value_Names)
            and then not Exported ("IOerror", Value_Names));
   exception
      when E : others =>
         Error ("prelude: exports",
                Ada.Exceptions.Exception_Message (E));
   end Test_Prelude_Exports;

   ------------------------
   -- Test_Export_Spaces --
   ------------------------

   procedure Test_Export_Spaces is
      use all type Leander.Environment.Element_Class;
      use all type Leander.Environment.Export_Space;
      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
   begin
      Context.New_Environment (Prelude);

      declare
         Exporter : constant Leander.Environment.Reference :=
                      Context.Load_Module_By_Name
                        ("Abstract", From_Dir => Fixture_Dir);
         Importer : constant Leander.Environment.Reference :=
                      Context.Load_Module
                        (Fixture_Dir & "/UseAbstract.hs");

         function Has
           (Name  : String;
            Class : Leander.Environment.Element_Class)
            return Boolean
         is (Importer.Exists (Leander.Names.To_Leander_Name (Name), Class));

      begin
         --  A type and a constructor that share a name are exported one
         --  at a time (#140). Box is exported as a type alone; Pack is
         --  exported as a constructor of Wrap, and the type Pack is not.
         Test ("module: a type exported alone is exported as a type",
               Exporter.Is_Exported ("Box", Type_Names));
         Test ("module: a type exported alone is not exported as a value",
               not Exporter.Is_Exported ("Box", Value_Names));
         Test ("module: a constructor exported is exported as a value",
               Exporter.Is_Exported ("Pack", Value_Names));
         Test ("module: a constructor exported is not exported as a type",
               not Exporter.Is_Exported ("Pack", Type_Names));

         Test ("module: an importer sees a type exported alone",
               Has ("Box", Type_Constructor));
         Test ("module: an importer does not see its constructor",
               not Has ("Box", Constructor));
         Test ("module: an importer sees an exported constructor",
               Has ("Pack", Constructor));
         Test ("module: an importer does not see the type of that name",
               not Has ("Pack", Type_Constructor));
      end;

      --  And an import list keeps them apart (#144).
      declare
         Type_Only : constant Leander.Environment.Reference :=
                       Context.Load_Module
                         (Fixture_Dir & "/UsePairType.hs");
         Hiding    : constant Leander.Environment.Reference :=
                       Context.Load_Module
                         (Fixture_Dir & "/UsePairHiding.hs");

         function Has
           (Env   : Leander.Environment.Reference;
            Name  : String;
            Class : Leander.Environment.Element_Class)
            return Boolean
         is (Env.Exists (Leander.Names.To_Leander_Name (Name), Class));

      begin
         Test ("module: importing a type alone brings in the type",
               Has (Type_Only, "Pair", Type_Constructor));
         Test ("module: importing a type alone leaves its constructor out",
               not Has (Type_Only, "Pair", Constructor));
         Test ("module: hiding a type hides the type",
               not Has (Hiding, "Pair", Type_Constructor));
         Test ("module: hiding a type hides a constructor of its name",
               not Has (Hiding, "Pair", Constructor));
         Test ("module: either way, the constructor is there qualified",
               Has (Type_Only, "Pair.Pair", Constructor)
               and then Has (Hiding, "Pair.Pair", Constructor));
      end;
   exception
      when E : others =>
         Error ("module: export spaces",
                Ada.Exceptions.Exception_Message (E));
   end Test_Export_Spaces;

end Leander.Tests.Modules;
