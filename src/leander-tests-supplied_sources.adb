with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Leander.Calls;
with Leander.Images;
with Leander.Parser;
with Leander.Sources;
with Leander.Values;

package body Leander.Tests.Supplied_Sources is

   use Ada.Strings.Unbounded;

   LF : constant Character := ASCII.LF;

   Fixtures : constant String := "./share/leander/tests/integration/supplied/";

   procedure Test_Header;
   procedure Test_Load;
   procedure Test_Replaced;
   procedure Test_Diagnostics;
   procedure Test_Shadowed;
   procedure Test_Withdrawn;
   procedure Test_Cache;
   procedure Test_Exports;

   procedure Forget (Modules : String);
   --  Forget each of the loaded modules named in Modules, separated by
   --  spaces, and withdraw their sources, so that a test leaves nothing
   --  behind for the next.

   function Messages (Items : Leander.Diagnostic_Array) return String;
   --  Each diagnostic imaged, joined with " | ".

   function New_Handle return Leander.Handle;
   --  A handle that reports only to its caller.

   ------------
   -- Forget --
   ------------

   procedure Forget (Modules : String) is
      Start : Positive := Modules'First;
   begin
      for I in Modules'Range loop
         if Modules (I) = ' ' or else I = Modules'Last then
            declare
               Last : constant Natural :=
                        (if Modules (I) = ' ' then I - 1 else I);
               Name : constant String := Modules (Start .. Last);
            begin
               Leander.Parser.Forget_Module (Name);
               Leander.Sources.Withdraw (Name);
            end;
            Start := I + 1;
         end if;
      end loop;
   end Forget;

   --------------
   -- Messages --
   --------------

   function Messages (Items : Leander.Diagnostic_Array) return String is
      Result : Unbounded_String;
   begin
      for Item of Items loop
         if Length (Result) > 0 then
            Append (Result, " | ");
         end if;
         Append (Result, Leander.Image (Item));
      end loop;
      return To_String (Result);
   end Messages;

   ----------------
   -- New_Handle --
   ----------------

   function New_Handle return Leander.Handle is
   begin
      return H : constant Leander.Handle := Leander.Create (256 * 1024) do
         H.Set_Echo (False);
      end return;
   end New_Handle;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
   begin
      Test_Header;
      Test_Load;
      Test_Replaced;
      Test_Diagnostics;
      Test_Shadowed;
      Test_Withdrawn;
      Test_Cache;
      Test_Exports;
   exception
      when E : others =>
         Error ("supplied sources",
                Ada.Exceptions.Exception_Information (E));
   end Run_Tests;

   ----------------
   -- Test_Cache --
   ----------------

   procedure Test_Cache is
      Cache     : constant String := "test_supplied_cache";
      Old_Cache : constant String := Leander.Images.Cache_Directory;
      Text      : constant String :=
                    "module SupCached where" & LF
                    & "cached :: Int" & LF
                    & "cached = sum [1 .. 10]" & LF;

      procedure Clean;

      -----------
      -- Clean --
      -----------

      procedure Clean is
      begin
         if Ada.Directories.Exists (Cache) then
            Ada.Directories.Delete_Tree (Cache);
         end if;
      end Clean;

   begin
      Clean;
      Leander.Images.Set_Cache_Directory (Cache);

      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied cache: supply", "SupCached",
               H.Supply (Text, "cached"));
         Test ("supplied cache: load", "",
               Messages (H.Load_Supplied ("SupCached")));
         Test ("supplied cache: compiled the first time",
               Leander.Parser.Image_Of_Module ("SupCached") = "");
         H.Cache_Images;
         H.Close;
      end;

      Leander.Parser.Forget_Module ("SupCached");

      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied cache: loads again", "",
               Messages (H.Load_Supplied ("SupCached")));
         Test ("supplied cache: from the cache",
               Leander.Parser.Image_Of_Module ("SupCached") /= ""
               and then Leander.Parser.Image_Of_Module ("SupCached")
                 = Leander.Images.Cached_Image_Path
                     ("SupCached",
                      Leander.Sources.Supplied_Path ("SupCached")));
         Test ("supplied cache: its value", "55", H.Evaluate ("cached"));
         H.Close;
      end;

      --  New text is a new image: the old one is not for it.
      Leander.Parser.Forget_Module ("SupCached");
      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied cache: new text", "SupCached",
               H.Supply (Text & "more :: Int" & LF & "more = 1" & LF, ""));
         Test ("supplied cache: new text loads", "",
               Messages (H.Load_Supplied ("SupCached")));
         Test ("supplied cache: new text is compiled",
               Leander.Parser.Image_Of_Module ("SupCached") = "");
         H.Close;
      end;

      Forget ("SupCached");
      Leander.Images.Set_Cache_Directory (Old_Cache);
      Clean;
   end Test_Cache;

   ----------------------
   -- Test_Diagnostics --
   ----------------------

   procedure Test_Diagnostics is
      H : Leander.Handle := New_Handle;
   begin
      Test ("supplied: a module with an error", "SupBad",
            H.Supply ("module SupBad where" & LF
                      & "bad :: Int" & LF
                      & "bad = 'x'" & LF,
                      "scripts/layouts/bad"));

      declare
         Items : constant Leander.Diagnostic_Array :=
                   H.Load_Supplied ("SupBad");
      begin
         Test ("supplied: the error is reported",
               Leander.Has_Errors (Items));
         Test ("supplied: against the source's origin",
               Items'Length > 0
               and then To_String (Items (Items'First).Position.File)
                 = "scripts/layouts/bad");
         Test ("supplied: at its line",
               Items'Length > 0
               and then Items (Items'First).Position.Line = 3);
      end;

      Test ("supplied: no source for a module",
            "no source is supplied for the module SupNowhere",
            Messages (H.Load_Supplied ("SupNowhere")));
      H.Close;
      Forget ("SupBad");
   end Test_Diagnostics;

   ------------------
   -- Test_Exports --
   ------------------

   procedure Test_Exports is
      use Leander.Values;
      H : Leander.Handle := New_Handle;
   begin
      --  As a host such as trellis would: a specification, a library of
      --  its own, and a script with exports, all supplied, then the
      --  script loaded and its exports called.
      Test ("supplied exports: specification", "SupSpec",
            H.Supply ("module SupSpec where" & LF
                      & "type Place = (Int, Int)" & LF
                      & "type Layout = Int -> [Place]" & LF,
                      "spec"));
      Test ("supplied exports: library", "SupGeometry",
            H.Supply ("module SupGeometry where" & LF
                      & "import SupSpec" & LF
                      & "column :: Int -> [Place]" & LF
                      & "column n = [ (i, i * 10) | i <- [1 .. n] ]" & LF,
                      "library/geometry"));
      Test ("supplied exports: script", "SupScript",
            H.Supply ("module SupScript where" & LF
                      & "import SupSpec" & LF
                      & "import SupGeometry" & LF
                      & "foreign export skit ""column"" column :: Layout" & LF
                      & "foreign export skit ""row"" row :: Layout" & LF
                      & "row :: Layout" & LF
                      & "row n = [ (y, x) | (x, y) <- column n ]" & LF,
                      "layouts/row"));
      Test ("supplied exports: load", "",
            Messages (H.Load_Supplied ("SupScript")));

      declare
         Layout : constant String := "Int -> [(Int, Int)]";
         Row    : constant Leander.Calls.Export :=
                    Leander.Calls.Find (H, "row", Layout);
         Column : constant Leander.Calls.Export :=
                    Leander.Calls.Find (H, "column", Layout);
      begin
         Test ("supplied exports: row", "[(10,1),(20,2)]",
               Image (Leander.Calls.Call (H, Row, [To_Value (2)])));
         Test ("supplied exports: column", "[(1,10)]",
               Image (Leander.Calls.Call (H, Column, [To_Value (1)])));
         Test ("supplied exports: by type",
               Leander.Calls.Export_Names (H, Layout)'Length = 2);
      end;
      H.Close;
      Forget ("SupScript SupGeometry SupSpec");
   end Test_Exports;

   -----------------
   -- Test_Header --
   -----------------

   procedure Test_Header is
      function Name (Text : String) return String
        renames Leander.Sources.Header_Module_Name;
   begin
      Test ("supplied header: plain", "Layouts.Tall",
            Name ("module Layouts.Tall where" & LF & "x = 1"));
      Test ("supplied header: after comments and a pragma", "Keys",
            Name ("{-# LANGUAGE Haskell2010 #-}" & LF
                  & "-- The key bindings." & LF
                  & "{- nested {- comment -} here -}" & LF
                  & "module Keys (onKey) where" & LF));
      Test ("supplied header: none", "", Name ("x = 1" & LF));
      Test ("supplied header: a longer word", "",
            Name ("modules = 1" & LF));
      Test ("supplied header: a lower case name", "",
            Name ("module keys where" & LF));
      Test ("supplied header: empty", "", Name (""));

      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied: no header supplies nothing", "",
               H.Supply ("x = 1" & LF, "headless"));
         H.Close;
      end;
   end Test_Header;

   ---------------
   -- Test_Load --
   ---------------

   procedure Test_Load is
      H : Leander.Handle := New_Handle;
   begin
      Test ("supplied: a library", "SupLib",
            H.Supply ("module SupLib where" & LF
                      & "double :: Int -> Int" & LF
                      & "double x = x * 2" & LF,
                      "library/double"));
      Test ("supplied: a module importing it and a library module",
            "SupMain",
            H.Supply ("module SupMain where" & LF
                      & "import SupLib" & LF
                      & "import Data.Char (toUpper, ord)" & LF
                      & "answer :: Int" & LF
                      & "answer = double 21" & LF
                      & "shout :: String" & LF
                      & "shout = map toUpper ""hi""" & LF,
                      "main"));
      Test ("supplied: load", "", Messages (H.Load_Supplied ("SupMain")));
      Test ("supplied: the module is the handle's", "SupMain",
            H.Current_Environment);
      Test ("supplied: a value from the imported module", "42",
            H.Evaluate ("answer"));
      Test ("supplied: a value from the library", "72",
            H.Evaluate ("ord (head shout)"));
      H.Close;
      Forget ("SupMain SupLib");
   end Test_Load;

   -------------------
   -- Test_Replaced --
   -------------------

   procedure Test_Replaced is
      Old_Handle : Leander.Handle := New_Handle;

      procedure Supply_Lib (Factor : String);

      ----------------
      -- Supply_Lib --
      ----------------

      procedure Supply_Lib (Factor : String) is
      begin
         Test ("supplied replaced: supply " & Factor, "SupScale",
               Old_Handle.Supply
                 ("module SupScale where" & LF
                  & "scale :: Int -> Int" & LF
                  & "scale x = x * " & Factor & LF,
                  "scale"));
      end Supply_Lib;

   begin
      Supply_Lib ("2");
      Test ("supplied replaced: user", "SupScaled",
            Old_Handle.Supply ("module SupScaled where" & LF
                               & "import SupScale" & LF
                               & "scaled :: Int" & LF
                               & "scaled = scale 10" & LF,
                               "scaled"));
      Test ("supplied replaced: first load", "",
            Messages (Old_Handle.Load_Supplied ("SupScaled")));
      Test ("supplied replaced: first value", "20",
            Old_Handle.Evaluate ("scaled"));

      Supply_Lib ("3");
      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied replaced: loads again", "",
               Messages (H.Load_Supplied ("SupScaled")));
         Test ("supplied replaced: the new text is compiled", "30",
               H.Evaluate ("scaled"));
         H.Close;
      end;

      Test ("supplied replaced: a handle that had it keeps it", "20",
            Old_Handle.Evaluate ("scaled"));
      Old_Handle.Close;
      Forget ("SupScaled SupScale");
   end Test_Replaced;

   -------------------
   -- Test_Shadowed --
   -------------------

   procedure Test_Shadowed is
      Importer : constant String := Fixtures & "UsesShadowed.hs";
   begin
      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied shadow: supply", "Shadowed",
               H.Supply ("module Shadowed where" & LF
                         & "shadowed :: Int" & LF
                         & "shadowed = 2" & LF,
                         "shadow"));
         Test ("supplied shadow: a file importing it", "",
               Messages (H.Load (Importer)));
         Test ("supplied shadow: the supplied source is imported", "2",
               H.Evaluate ("viaShadowed"));
         H.Close;
      end;

      Forget ("UsesShadowed Shadowed");

      declare
         H : Leander.Handle := New_Handle;
      begin
         Test ("supplied shadow: withdrawn, loads again", "",
               Messages (H.Load (Importer)));
         Test ("supplied shadow: the file is imported", "1",
               H.Evaluate ("viaShadowed"));
         H.Close;
      end;

      Forget ("UsesShadowed Shadowed");
   end Test_Shadowed;

   --------------------
   -- Test_Withdrawn --
   --------------------

   procedure Test_Withdrawn is
      H : Leander.Handle := New_Handle;
   begin
      Test ("supplied withdrawn: supply", "SupGone",
            H.Supply ("module SupGone where" & LF
                      & "gone :: Int" & LF
                      & "gone = 1" & LF,
                      "gone"));
      Test ("supplied withdrawn: importer", "SupLeft",
            H.Supply ("module SupLeft where" & LF
                      & "import SupGone" & LF
                      & "left :: Int" & LF
                      & "left = gone" & LF,
                      "left"));
      H.Withdraw ("SupGone");

      declare
         Items : constant Leander.Diagnostic_Array :=
                   H.Load_Supplied ("SupLeft");
      begin
         Test ("supplied withdrawn: the import fails",
               Leander.Has_Errors (Items)
               and then Ada.Strings.Fixed.Index (Messages (Items), "SupGone")
                          > 0);
      end;

      H.Withdraw_All;
      Test ("supplied withdrawn: all",
            not Leander.Sources.Is_Supplied ("SupLeft"));
      H.Close;
      Forget ("SupLeft SupGone");
   end Test_Withdrawn;

end Leander.Tests.Supplied_Sources;
