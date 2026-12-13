with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander.Environment;
with Leander.Errors;
with Leander.Handles;
with Leander.Images;
with Leander.IO;
with Leander.Parser;
with Skit;

package body Leander.Tests.Foreign_Exports is

   use Ada.Strings.Unbounded;

   Modules_Root : constant String :=
                    "./share/leander/tests/integration/modules/";

   procedure Test_Recorded;
   procedure Test_Imported;
   procedure Test_Rejected;
   procedure Test_Forced;
   procedure Test_Images;

   type Recording_IO is new Leander.IO.Local_IO_Type with null record;
   --  What a program writes to standard output goes to Recorded.

   overriding procedure Put
     (This       : in out Recording_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character);

   Recorded : Unbounded_String;
   Recorder : aliased Recording_IO;

   function Call_Failure
     (Handle    : Leander.Handle;
      Name      : String;
      Arguments : Skit.Object_Array := [])
      return String;
   --  Call the export Name with Arguments: "" if it succeeds, or the name
   --  of the exception it fails with.

   procedure Check_Export
     (Env    : Leander.Environment.Reference;
      Name   : String;
      Module : String;
      T      : String);
   --  Env has the export Name, declared by Module, of type T, compiled to
   --  the binding Module.export<Name>.

   procedure Check_Diagnostics
     (Label    : String;
      Path     : String;
      Expected : String);
   --  Loading Path reports Expected: each diagnostic imaged, joined with
   --  " | ".

   ------------------
   -- Call_Failure --
   ------------------

   function Call_Failure
     (Handle    : Leander.Handle;
      Name      : String;
      Arguments : Skit.Object_Array := [])
      return String
   is
   begin
      Handle.H.Evaluate_Export (Name, Arguments);
      declare
         Result : constant String := Handle.H.Pop;
         pragma Unreferenced (Result);
      begin
         return "";
      end;
   exception
      when E : others =>
         return Ada.Exceptions.Exception_Name (E);
   end Call_Failure;

   ------------------
   -- Check_Export --
   ------------------

   procedure Check_Export
     (Env    : Leander.Environment.Reference;
      Name   : String;
      Module : String;
      T      : String)
   is
   begin
      if not Env.Has_Foreign_Export (Name) then
         Test ("foreign export: " & Name & " is recorded", False);
         return;
      end if;
      Test ("foreign export: " & Name & "'s type",
            T, Env.Foreign_Export_Type (Name).Show);
      Test ("foreign export: " & Name & "'s module",
            Module, Env.Foreign_Export_Module (Name));
      Test ("foreign export: " & Name & "'s binding",
            Module & ".export<" & Name & ">",
            Env.Foreign_Export_Binding (Name));
   end Check_Export;

   -----------------------
   -- Check_Diagnostics --
   -----------------------

   procedure Check_Diagnostics
     (Label    : String;
      Path     : String;
      Expected : String)
   is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
      Found  : Unbounded_String;
   begin
      Handle.Set_Echo (False);
      for Item of Handle.Load (Modules_Root & Path) loop
         if Found /= Null_Unbounded_String then
            Append (Found, " | ");
         end if;
         Append (Found, Leander.Image (Item));
      end loop;
      Test (Label, Expected, To_String (Found));
      Handle.Close;
   end Check_Diagnostics;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This       : in out Recording_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character)
   is
      pragma Unreferenced (This);
   begin
      if File_Index = Leander.IO.Standard_Output then
         Append (Recorded,
                 Character'Val (Wide_Wide_Character'Pos (Value) mod 256));
      end if;
   end Put;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
   begin
      Test_Recorded;
      Test_Imported;
      Test_Rejected;
      Test_Forced;
      Test_Images;
   end Run_Tests;

   -----------------
   -- Test_Forced --
   -----------------

   procedure Test_Forced is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      Handle.Set_Echo (False);
      Test ("forced: a module of exports loads",
            not Leander.Has_Errors
              (Handle.Load (Modules_Root & "Forcing.hs")));
      Handle.H.Set_IO (Recorder'Access);

      Test ("forced: every element of a list",
            "LEANDER.RUNTIME_ERROR", Call_Failure (Handle, "partial"));
      Test ("forced: every field of a tuple",
            "LEANDER.RUNTIME_ERROR", Call_Failure (Handle, "deep"));

      Handle.Set_Step_Limit (100_000);
      Test ("forced: an endless list, within the step limit",
            "SKIT.STEP_LIMIT_EXCEEDED", Call_Failure (Handle, "endless"));
      Handle.Set_Step_Limit (0);

      Recorded := Null_Unbounded_String;
      Test ("forced: an action is run", "", Call_Failure (Handle, "hello"));
      Test ("forced: once", "hello" & ASCII.LF, To_String (Recorded));

      Test ("forced: a function's result",
            "", Call_Failure (Handle, "pairs", [Skit.To_Object (3)]));

      Recorded := Null_Unbounded_String;
      Handle.H.Evaluate_Export
        ("answer", [Skit.To_Object (6), Skit.To_Object (7)]);
      Test ("forced: an action's result", "42", Handle.H.Pop);
      Test ("forced: and its effect",
            "answering" & ASCII.LF, To_String (Recorded));

      Handle.H.Set_IO (Leander.IO.Local_IO);
      Handle.Close;
   end Test_Forced;

   -----------------
   -- Test_Images --
   -----------------

   procedure Test_Images is
      Cache     : constant String := "test_export_cache";
      Sources   : constant String := "test_export_sources";
      Lib_Path  : constant String := Sources & "/ImgExportLib.hs";
      Main_Path : constant String := Sources & "/ImgExportMain.hs";
      Old_Cache : constant String := Leander.Images.Cache_Directory;
      LF        : constant Character := ASCII.LF;

      procedure Write_Text (Path, Text : String);
      procedure Forget;
      procedure Clean;

      function From_Cache (Module, Path : String) return Boolean
      is (Leander.Parser.Image_Of_Module (Module) /= ""
          and then Leander.Parser.Image_Of_Module (Module)
            = Leander.Images.Cached_Image_Path (Module, Path));

      -----------
      -- Clean --
      -----------

      procedure Clean is
      begin
         if Ada.Directories.Exists (Cache) then
            Ada.Directories.Delete_Tree (Cache);
         end if;
         if Ada.Directories.Exists (Sources) then
            Ada.Directories.Delete_Tree (Sources);
         end if;
      end Clean;

      ------------
      -- Forget --
      ------------

      procedure Forget is
      begin
         Leander.Parser.Forget_Module ("ImgExportMain");
         Leander.Parser.Forget_Module ("ImgExportLib");
      end Forget;

      ----------------
      -- Write_Text --
      ----------------

      procedure Write_Text (Path, Text : String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Directories.Create_Path
           (Ada.Directories.Containing_Directory (Path));
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
         Ada.Text_IO.Put (File, Text);
         Ada.Text_IO.Close (File);
      end Write_Text;

   begin
      Clean;
      Write_Text (Lib_Path,
                  "module ImgExportLib where" & LF
                  & "type Spot = (Int, Int)" & LF
                  & "foreign export skit ""corner"" corner :: Int -> [Spot]"
                  & LF
                  & "corner :: Int -> [Spot]" & LF
                  & "corner n = [(n, n)]" & LF);
      Write_Text (Main_Path,
                  "module ImgExportMain where" & LF
                  & "import ImgExportLib" & LF
                  & "foreign export skit ""product"" times"
                  & " :: Int -> Int -> IO Int" & LF
                  & "times :: Int -> Int -> IO Int" & LF
                  & "times x y = putStrLn ""times"" >> return (x * y)" & LF);
      Leander.Images.Set_Cache_Directory (Cache);

      Forget;
      declare
         H : Leander.Handle := Leander.Create (256 * 1024);
      begin
         H.Load_Module (Main_Path);
         Test ("foreign export images: compiled the first time",
               Leander.Parser.Image_Of_Module ("ImgExportMain") = "");
         H.Cache_Images;
         H.Close;
      end;

      Forget;
      declare
         H       : Leander.Handle := Leander.Create (256 * 1024);
         Context : Leander.Parser.Parse_Context;
      begin
         H.Load_Module (Main_Path);
         Test ("foreign export images: the module is built from its image",
               From_Cache ("ImgExportMain", Main_Path));
         Test ("foreign export images: and so is the one it imports",
               From_Cache ("ImgExportLib", Lib_Path));

         declare
            Env : constant Leander.Environment.Reference :=
                    Context.Load_Module (Main_Path);
         begin
            Check_Export (Env, "product", "ImgExportMain",
                          "Int -> Int -> IO Int");
            Check_Export (Env, "corner", "ImgExportLib",
                          "Int -> [(Int,Int)]");
            Test ("foreign export images: no others",
                  Env.Foreign_Export_Names'Length = 2);
         end;

         --  The bindings came from the images, and still force their
         --  results.
         H.H.Set_IO (Recorder'Access);
         Recorded := Null_Unbounded_String;
         H.H.Evaluate_Export
           ("product", [Skit.To_Object (6), Skit.To_Object (7)]);
         Test ("foreign export images: a call", "42", H.H.Pop);
         Test ("foreign export images: its effect, once",
               "times" & LF, To_String (Recorded));
         Test ("foreign export images: an imported export's call",
               "", Call_Failure (H, "corner", [Skit.To_Object (3)]));
         H.H.Set_IO (Leander.IO.Local_IO);
         H.Close;
      end;

      Forget;
      Leander.Images.Set_Cache_Directory (Old_Cache);
      Clean;
   end Test_Images;

   -------------------
   -- Test_Imported --
   -------------------

   procedure Test_Imported is
      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
      pragma Unreferenced (Prelude);
      Errors  : constant Natural := Leander.Errors.Error_Count;
      Env     : constant Leander.Environment.Reference :=
                  Context.Load_Module (Modules_Root & "ExportsImporter.hs");
   begin
      Test ("foreign export: an importer loads",
            Leander.Errors.Error_Count = Errors);
      Check_Export (Env, "double", "ExportsImporter", "Int -> Int");
      --  Through a qualified import with an empty list.
      Check_Export (Env, "full", "Exports",
                    "Int -> Int -> Int -> Int -> Int -> "
                    & "[(Int,Int,Int,Int,Int)]");
      Test ("foreign export: an importer has every export",
            Env.Foreign_Export_Names'Length = 9);
   end Test_Imported;

   -------------------
   -- Test_Recorded --
   -------------------

   procedure Test_Recorded is
      Context : Leander.Parser.Parse_Context;
      Prelude : constant Leander.Environment.Reference :=
                  Context.Load_Module
                    ("./share/leander/modules/Prelude.hs");
      pragma Unreferenced (Prelude);
      Errors  : constant Natural := Leander.Errors.Error_Count;
      Env     : constant Leander.Environment.Reference :=
                  Context.Load_Module (Modules_Root & "Exports.hs");
   begin
      Test ("foreign export: a module of exports loads",
            Leander.Errors.Error_Count = Errors);
      --  The types are as expanded: the host's synonyms and String.
      Check_Export (Env, "full", "Exports",
                    "Int -> Int -> Int -> Int -> Int -> "
                    & "[(Int,Int,Int,Int,Int)]");
      Check_Export (Env, "keys", "Exports", "Int -> Int -> IO ()");
      Check_Export (Env, "greeting", "Exports", "[Char]");
      Check_Export (Env, "swap", "Exports", "(Int,Bool) -> (Bool,Int)");
      --  A polymorphic entity, and a class-constrained one, at an
      --  instance of their types.
      Check_Export (Env, "count", "Exports", "[Bool] -> Int");
      Check_Export (Env, "member", "Exports", "Int -> [Int] -> Bool");
      Check_Export (Env, "unit", "Exports", "()");
      --  A synonym declared after the export.
      Check_Export (Env, "later", "Exports", "Char -> [Char]");
      Test ("foreign export: no others",
            Env.Foreign_Export_Names'Length = 8);
   end Test_Recorded;

   -------------------
   -- Test_Rejected --
   -------------------

   procedure Test_Rejected is
   begin
      Check_Diagnostics
        ("foreign export: declarations a module may not make",
         "bad/BadExports.hs",
         "BadExports.hs:4:16: only skit exports are supported"
         & " | BadExports.hs:5:21: an export's name is letters, digits and"
         & " underscores, starting with a letter: ""no name"""
         & " | BadExports.hs:6:1: foreign export ""context"": an export's"
         & " type has no context"
         & " | BadExports.hs:12:1: foreign export ""twice"" is declared"
         & " twice"
         & " | BadExports.hs:7:1: foreign export ""general"": a -> a has a"
         & " type variable"
         & " | BadExports.hs:8:1: foreign export ""maybe"": Maybe Int is"
         & " not a type a host can exchange"
         & " | BadExports.hs:9:1: foreign export ""action"": IO Int -> Int"
         & " is not a type a host can exchange"
         & " | BadExports.hs:10:1: foreign export ""function"":"
         & " (Int -> Int) -> Int is not a type a host can exchange");
      Check_Diagnostics
        ("foreign export: an entity of another type",
         "bad/BadExportType.hs",
         "BadExportType.hs:7:1: inference failed: foreign export ""wrong"""
         & " :: Int -> Bool");
      Check_Diagnostics
        ("foreign export: an entity the module lacks",
         "bad/BadExportEntity.hs",
         "BadExportEntity.hs:4:1: unbound variable: missing");
      Check_Diagnostics
        ("foreign export: two imported exports of one name",
         "bad/BadExportClash.hs",
         "foreign export ""tall"" is declared by both ExportClashA and"
         & " ExportClashB");
      Check_Diagnostics
        ("foreign export: an export an import already has",
         "bad/BadExportImported.hs",
         "BadExportImported.hs:9:1: foreign export ""full"" is already"
         & " declared by Exports");
   end Test_Rejected;

end Leander.Tests.Foreign_Exports;
