with Ada.Strings.Unbounded;

with Leander.Environment;
with Leander.Errors;
with Leander.Parser;

package body Leander.Tests.Foreign_Exports is

   use Ada.Strings.Unbounded;

   Modules_Root : constant String :=
                    "./share/leander/tests/integration/modules/";

   procedure Test_Recorded;
   procedure Test_Imported;
   procedure Test_Rejected;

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

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
   begin
      Test_Recorded;
      Test_Imported;
      Test_Rejected;
   end Run_Tests;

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
