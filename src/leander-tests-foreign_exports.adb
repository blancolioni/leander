with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander.Calls;
with Leander.Environment;
with Leander.Errors;
with Leander.Handles;
with Leander.Images;
with Leander.IO;
with Leander.Parser;
with Leander.Values;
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
   procedure Test_Calls;
   procedure Test_Doubles;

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
      Test_Calls;
      Test_Doubles;
   end Run_Tests;

   ----------------
   -- Test_Calls --
   ----------------

   procedure Test_Calls is
      use Leander.Values;
      use type Leander.Calls.Name_Array;

      Handle : Leander.Handle := Leander.Create (256 * 1024);

      function Result_Image
        (Name      : String;
         Expected  : String;
         Arguments : Value_Array := [])
         return String;
      --  The result of calling Name, found at type Expected, imaged.

      function Raises_Argument_Error
        (Name      : String;
         Expected  : String;
         Arguments : Value_Array)
         return Boolean;

      ---------------------------
      -- Raises_Argument_Error --
      ---------------------------

      function Raises_Argument_Error
        (Name      : String;
         Expected  : String;
         Arguments : Value_Array)
         return Boolean
      is
      begin
         declare
            Result : constant Value :=
                       Leander.Calls.Call
                         (Handle,
                          Leander.Calls.Find (Handle, Name, Expected),
                          Arguments);
            pragma Unreferenced (Result);
         begin
            return False;
         end;
      exception
         when Leander.Calls.Argument_Error =>
            return True;
      end Raises_Argument_Error;

      ------------------
      -- Result_Image --
      ------------------

      function Result_Image
        (Name      : String;
         Expected  : String;
         Arguments : Value_Array := [])
         return String
      is
         Outcome : constant Leander.Calls.Call_Outcome :=
                     Leander.Calls.Try_Call
                       (Handle,
                        Leander.Calls.Find (Handle, Name, Expected),
                        Arguments);
      begin
         if Outcome.Succeeded then
            return Image (Outcome.Result);
         else
            return "failed: " & To_String (Outcome.Message);
         end if;
      end Result_Image;

   begin
      Handle.Set_Echo (False);

      --  Values.
      Test ("values: an integer", "42", Image (To_Value (42)));
      Test ("values: a string", "hi", To_String (To_Value ("hi")));
      Test ("values: a string's image", """hi""", Image (To_Value ("hi")));
      Test ("values: an empty list", "[]", Image (List ([])));
      Test ("values: a tuple", "(1,'c',True,())",
            Image (Tuple ([To_Value (1), To_Value ('c'), To_Value (True),
                           Unit])));
      Test ("values: a list", "[1,2]",
            Image (List ([To_Value (1), To_Value (2)])));

      Test ("calls: a module of exports loads",
            not Leander.Has_Errors
              (Handle.Load (Modules_Root & "Exports.hs")));

      --  Finding exports by name and type.
      Test ("calls: an export, by its type in full",
            Leander.Calls.Is_Export
              (Handle, "full",
               "Int -> Int -> Int -> Int -> Int -> [(Int,Int,Int,Int,Int)]"));
      Test ("calls: an export, by the host's synonym",
            Leander.Calls.Is_Export (Handle, "full", "Layout"));
      Test ("calls: not at another type",
            not Leander.Calls.Is_Export (Handle, "full", "Int -> Int"));
      Test ("calls: not an export",
            not Leander.Calls.Is_Export (Handle, "fill", "Layout"));
      declare
         Raised : Boolean := False;
      begin
         begin
            declare
               Found : constant Leander.Calls.Export :=
                         Leander.Calls.Find (Handle, "full", "OnKey");
               pragma Unreferenced (Found);
            begin
               null;
            end;
         exception
            when Leander.Calls.Export_Error =>
               Raised := True;
         end;
         Test ("calls: finding at another type raises Export_Error",
               Raised);
      end;
      declare
         Raised : Boolean := False;
      begin
         begin
            Raised := Leander.Calls.Is_Export (Handle, "full", "Int ->");
            Raised := False;
         exception
            when Leander.Compile_Error =>
               Raised := True;
         end;
         Test ("calls: an expected type that is not one", Raised);
      end;
      Test ("calls: the exports of a type",
            Leander.Calls.Export_Names (Handle, "OnKey")
            = [To_Unbounded_String ("keys")]);
      Test ("calls: none of another",
            Leander.Calls.Export_Names (Handle, "Char -> Int")'Length = 0);

      --  Calls, each kind of argument and result.
      Test ("calls: a layout", "[(1,0,24,1024,744)]",
            Result_Image ("full", "Layout",
                          [To_Value (0), To_Value (24), To_Value (1024),
                           To_Value (744), To_Value (1)]));
      Test ("calls: an empty result", "[]",
            Result_Image ("full", "Layout",
                          [To_Value (0), To_Value (0), To_Value (1),
                           To_Value (1), To_Value (0)]));
      Test ("calls: tuples in and out", "(True,3)",
            Result_Image ("swap", "(Int, Bool) -> (Bool, Int)",
                          [Tuple ([To_Value (3), To_Value (True)])]));
      Test ("calls: a string", """hello""",
            Result_Image ("greeting", "String"));
      Test ("calls: a list argument", "2",
            Result_Image ("count", "[Bool] -> Int",
                          [List ([To_Value (True), To_Value (False)])]));
      Test ("calls: a class-constrained export", "True",
            Result_Image ("member", "Int -> [Int] -> Bool",
                          [To_Value (2),
                           List ([To_Value (1), To_Value (2)])]));
      Test ("calls: False", "False",
            Result_Image ("member", "Int -> [Int] -> Bool",
                          [To_Value (5), List ([])]));
      Test ("calls: unit", "()", Result_Image ("unit", "()"));
      Test ("calls: a character in, a string out", """xx""",
            Result_Image ("later", "Char -> String", [To_Value ('x')]));
      Test ("calls: an action", "()",
            Result_Image ("keys", "OnKey", [To_Value (1), To_Value (2)]));

      --  The host's mistakes, before anything runs.
      Test ("calls: too few arguments",
            Raises_Argument_Error ("full", "Layout", [To_Value (1)]));
      Test ("calls: an argument of another type",
            Raises_Argument_Error
              ("swap", "(Int, Bool) -> (Bool, Int)",
               [Tuple ([To_Value (True), To_Value (3)])]));
      Test ("calls: a list with an element of another type",
            Raises_Argument_Error
              ("count", "[Bool] -> Int", [List ([To_Value (1)])]));
      Test ("calls: the handle calls again", "1",
            Result_Image ("count", "[Bool] -> Int",
                          [List ([To_Value (True)])]));

      --  Building and reading through collections: each argument is
      --  bigger than the core has free, so the collector runs while it
      --  is half built on the stack.
      declare
         Items : Value_Array (1 .. 20_000);
         Good  : Boolean := True;
      begin
         for I in Items'Range loop
            Items (I) := To_Value (I mod 3 = 0);
         end loop;
         for Round in 1 .. 10 loop
            Good := Good
              and then Result_Image ("count", "[Bool] -> Int",
                                     [List (Items)]) = "20000";
         end loop;
         Test ("calls: big arguments, through collections", Good);
      end;

      declare
         Good : Boolean := True;
      begin
         for Round in 1 .. 300 loop
            Good := Good
              and then Result_Image
                ("full", "Layout",
                 [To_Value (Round), To_Value (0), To_Value (100),
                  To_Value (100), To_Value (1)])
              = "[(1," & Ada.Strings.Fixed.Trim (Round'Image,
                                                Ada.Strings.Left)
                & ",0,100,100)]";
         end loop;
         Test ("calls: 300 in a row on one handle", Good);
      end;

      Handle.Close;

      --  Failures, as values.
      declare
         Forced : Leander.Handle := Leander.Create (256 * 1024);
      begin
         Forced.Set_Echo (False);
         Test ("calls: the forcing module loads",
               not Leander.Has_Errors
                 (Forced.Load (Modules_Root & "Forcing.hs")));
         declare
            Outcome : constant Leander.Calls.Call_Outcome :=
                        Leander.Calls.Try_Call
                          (Forced,
                           Leander.Calls.Find (Forced, "partial", "[Int]"));
         begin
            Test ("calls: a failure is a value",
                  not Outcome.Succeeded
                  and then Outcome.Kind = Leander.Error_Call
                  and then To_String (Outcome.Message) = "boom");
         end;
         Forced.Set_Step_Limit (100_000);
         declare
            Outcome : constant Leander.Calls.Call_Outcome :=
                        Leander.Calls.Try_Call
                          (Forced,
                           Leander.Calls.Find (Forced, "endless", "[Int]"));
         begin
            Test ("calls: the step limit is a value",
                  not Outcome.Succeeded
                  and then Outcome.Kind = Leander.Step_Limit);
         end;
         Forced.Set_Step_Limit (0);
         Forced.H.Set_IO (Recorder'Access);
         Recorded := Null_Unbounded_String;
         Test ("calls: after failures, an action's result", "42",
               Image (Leander.Calls.Call
                        (Forced,
                         Leander.Calls.Find
                           (Forced, "answer", "Int -> Int -> IO Int"),
                         [To_Value (6), To_Value (7)])));
         Test ("calls: and its effect, once",
               "answering" & ASCII.LF, To_String (Recorded));
         Forced.H.Set_IO (Leander.IO.Local_IO);
         Forced.Close;
      end;
   end Test_Calls;

   ------------------
   -- Test_Doubles --
   ------------------

   procedure Test_Doubles is
      use Leander.Values;

      pragma Validity_Checks (Off);
      --  Some of these are infinities and NaNs.

      Handle : Leander.Handle := Leander.Create (256 * 1024);

      function Call
        (Name      : String;
         Expected  : String;
         Arguments : Value_Array)
         return Value
      is (Leander.Calls.Call
          (Handle, Leander.Calls.Find (Handle, Name, Expected), Arguments));

      function Scale (Factor, X : Value) return Value
      is (Call ("scale", "Double -> Double -> Double", [Factor, X]));

      function Rejects (Factor : Value) return Boolean;
      --  scale raises Argument_Error for Factor.

      -------------
      -- Rejects --
      -------------

      function Rejects (Factor : Value) return Boolean is
      begin
         declare
            Result : constant Value := Scale (Factor, To_Value (1.0));
            pragma Unreferenced (Result);
         begin
            return False;
         end;
      exception
         when Leander.Calls.Argument_Error =>
            return True;
      end Rejects;

   begin
      Handle.Set_Echo (False);

      Test ("values: a double", "1.5", Image (To_Value (1.5)));
      Test ("values: a double as show writes it", "[0.1,-2.0,1.0e-2]",
            Image (List ([To_Value (0.1), To_Value (-2.0),
                          To_Value (0.01)])));
      Test ("values: a double back", To_Double (To_Value (0.1)) = 0.1);

      Test ("doubles: a module of exports loads",
            not Leander.Has_Errors
              (Handle.Load ("./share/leander/tests/bindings/Meter.hs")));
      Test ("doubles: in and out",
            To_Double (Scale (To_Value (1.5), To_Value (-3.0))) = -4.5);
      Test ("doubles: a whole one is still a double", "6.0",
            Image (Scale (To_Value (2.0), To_Value (3.0))));
      Test ("doubles: negative zero", "-0.0",
            Image (Scale (To_Value (-1.0), To_Value (0.0))));
      Test ("doubles: a list in", "2.5",
            Image (Call ("mean", "[Double] -> Double",
                         [List ([To_Value (1.0), To_Value (4.0)])])));
      Test ("doubles: lists in and out", "[1.5,3.75]",
            Image (Call ("running", "[Double] -> [Double]",
                         [List ([To_Value (1.5), To_Value (2.25)])])));
      Test ("doubles: beside an Int", "(-2,-0.5)",
            Image (Call ("split", "Double -> (Int, Double)",
                         [To_Value (-2.5)])));
      Test ("doubles: in tuples in lists", "[(""b"",2.5)]",
            Image (Call ("above",
                         "Double -> [(String, Double)]"
                         & " -> [(String, Double)]",
                         [To_Value (2.0),
                          List ([Tuple ([To_Value ("a"), To_Value (1.0)]),
                                 Tuple ([To_Value ("b"),
                                         To_Value (2.5)])])])));

      --  Infinities and NaNs, out and back in. 1.0e30 squared
      --  once is past a Tagged_32 float's range, and four times over is
      --  past an IEEE double's.
      declare
         Infinite : Value := To_Value (1.0e30);
         Nan      : constant Value :=
                      Call ("mean", "[Double] -> Double", [List ([])]);
      begin
         for I in 1 .. 4 loop
            Infinite := Scale (Infinite, Infinite);
         end loop;
         Test ("doubles: an infinity out", "Infinity", Image (Infinite));
         Test ("doubles: as a Long_Float",
               To_Double (Infinite) > Long_Float'Last);
         Test ("doubles: and in", "-Infinity",
               Image (Scale (To_Value (-1.0), Infinite)));
         Test ("doubles: a NaN out", "NaN", Image (Nan));
         Test ("doubles: and in", "NaN",
               Image (Scale (To_Value (1.0), Nan)));
      end;

      Test ("doubles: an Int is not one", Rejects (To_Value (1)));
      Test ("doubles: nor a string", Rejects (To_Value ("1.5")));

      --  Between them, far more than the core holds: the collector runs
      --  as arguments are built and results are read.
      declare
         Items : constant Value_Array (1 .. 4_000) :=
                   [others => To_Value (0.5)];
         Good  : Boolean := True;
      begin
         for Round in 1 .. 40 loop
            Good := Good
              and then Length (Call ("running", "[Double] -> [Double]",
                                     [List (Items)])) = Items'Length;
         end loop;
         Test ("doubles: lists in and out, through collections", Good);
      end;
      Handle.Close;
   exception
      when E : others =>
         Error ("doubles", Ada.Exceptions.Exception_Information (E));
         Handle.Close;
   end Test_Doubles;

   pragma Validity_Checks (On);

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
      Test ("forced: every element of a list of doubles",
            "LEANDER.RUNTIME_ERROR", Call_Failure (Handle, "doubles"));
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
                  & "corner n = [(n, n)]" & LF
                  & "foreign export skit ""half"" half :: Double -> Double"
                  & LF
                  & "half :: Double -> Double" & LF
                  & "half x = 0.5 * x" & LF);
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
                  Env.Foreign_Export_Names'Length = 3);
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
         Test ("foreign export images: a call with a double", "1.25",
               Leander.Values.Image
                 (Leander.Calls.Call
                      (H, Leander.Calls.Find (H, "half", "Double -> Double"),
                       [Leander.Values.To_Value (2.5)])));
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
