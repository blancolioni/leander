with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander.Bindings;

package body Leander.Tests.Bindings is

   use Ada.Strings.Unbounded;

   Root : constant String := "./share/leander/tests/bindings/";

   NL : constant String := [1 => Character'Val (10)];

   function Read_File (Path : String) return String;
   --  The text of the file at Path, each line ended by a line feed.

   function First_Difference (Expected, Found : String) return String;
   --  "" when Expected and Found are the same text, otherwise the first
   --  line where they differ, and both lines.

   procedure Test_Generated
     (Source       : String;
      Package_Name : String;
      Expected     : String);
   --  Binding the module Source writes the package Expected, the same
   --  as the files expected/ has for it. Package_Name is what is asked
   --  for: "" for the default.

   procedure Test_Rejected
     (Source   : String;
      Expected : String);
   --  Binding the module bad/Source fails with the message Expected.

   procedure Test_Package_Names;

   ----------------------
   -- First_Difference --
   ----------------------

   function First_Difference (Expected, Found : String) return String is
      E    : Positive := Expected'First;
      F    : Positive := Found'First;
      Line : Positive := 1;

      function Line_At (Text : String; Start : Positive) return String;

      -------------
      -- Line_At --
      -------------

      function Line_At (Text : String; Start : Positive) return String is
         Last : Natural := Start - 1;
      begin
         while Last < Text'Last and then Text (Last + 1) /= NL (1) loop
            Last := Last + 1;
         end loop;
         return Text (Start .. Last);
      end Line_At;

   begin
      if Expected = Found then
         return "";
      end if;

      loop
         declare
            Expected_Line : constant String :=
                              (if E <= Expected'Last
                               then Line_At (Expected, E) else "<end>");
            Found_Line    : constant String :=
                              (if F <= Found'Last
                               then Line_At (Found, F) else "<end>");
         begin
            if Expected_Line /= Found_Line then
               return "line" & Line'Image & ": expected [" & Expected_Line
                 & "], found [" & Found_Line & "]";
            end if;
            E := E + Expected_Line'Length + 1;
            F := F + Found_Line'Length + 1;
            Line := Line + 1;
         end;
      end loop;
   end First_Difference;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return String is
      File   : Ada.Text_IO.File_Type;
      Result : Unbounded_String;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         Append (Result, Ada.Text_IO.Get_Line (File) & NL);
      end loop;
      Ada.Text_IO.Close (File);
      return To_String (Result);
   end Read_File;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
   begin
      Test_Package_Names;

      Test_Generated ("TrellisHost.hs", "Trellis_Host_Binding",
                      "Trellis_Host_Binding");
      Test_Generated ("Script.hs", "", "Script_Binding");
      Test_Generated ("Meter.hs", "", "Meter_Binding");

      Test_Rejected
        ("NoKinds.hs",
         "the module NoKinds declares no foreign export, and no type"
         & " synonym for a function or an action: it has nothing to bind");
      Test_Rejected
        ("ListOfLists.hs",
         "Grid: [[Int]] is a list of lists, which --ada-binding can't"
         & " write; use Leander.Calls");
      Test_Rejected
        ("ListInTuple.hs",
         "Row: (Int,[Int]) has a field of type [Int], which --ada-binding"
         & " can't write; use Leander.Calls");
      Test_Rejected
        ("UnitArgument.hs",
         "Poke: an argument of type (), which --ada-binding can't write;"
         & " use Leander.Calls");
      Test_Rejected
        ("NotHostType.hs",
         "Lookup: Int -> Maybe Int is not a type a host can exchange");
      Test_Rejected
        ("AdaReserved.hs",
         "Range is not an Ada identifier, so it can't name a kind");
      Test_Rejected
        ("KindClash.hs",
         "Layout: the binding would declare Layout twice; rename one of"
         & " the module's types");
   end Run_Tests;

   --------------------
   -- Test_Generated --
   --------------------

   procedure Test_Generated
     (Source       : String;
      Package_Name : String;
      Expected     : String)
   is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      if Leander.Has_Errors (Handle.Load (Root & Source)) then
         Fail ("binding " & Source, Expected, "the module did not compile");
         Handle.Close;
         return;
      end if;

      declare
         Text : constant Leander.Bindings.Binding_Text :=
                  Leander.Bindings.Generate (Handle, Package_Name);
      begin
         Test ("binding " & Source & ": package", Expected,
               To_String (Text.Package_Name));
         Test ("binding " & Source & ": spec", "",
               First_Difference
                 (Read_File
                    (Root & "expected/"
                     & Leander.Bindings.File_Name (Expected, "ads")),
                  To_String (Text.Spec)));
         Test ("binding " & Source & ": body", "",
               First_Difference
                 (Read_File
                    (Root & "expected/"
                     & Leander.Bindings.File_Name (Expected, "adb")),
                  To_String (Text.Implementation)));
      end;

      begin
         declare
            Text : constant Leander.Bindings.Binding_Text :=
                     Leander.Bindings.Generate (Handle, "Two Words");
            pragma Unreferenced (Text);
         begin
            Fail ("binding " & Source & ": package name",
                  "Two Words is not an Ada package name",
                  "generated a binding");
         end;
      exception
         when E : Leander.Bindings.Binding_Error =>
            Test ("binding " & Source & ": package name",
                  "Two Words is not an Ada package name",
                  Ada.Exceptions.Exception_Message (E));
      end;

      Handle.Close;
   exception
      when E : others =>
         Error ("binding " & Source,
                Ada.Exceptions.Exception_Information (E));
         Handle.Close;
   end Test_Generated;

   ------------------------
   -- Test_Package_Names --
   ------------------------

   procedure Test_Package_Names is
   begin
      Test ("binding: default package name", "Trellis_Host_Binding",
            Leander.Bindings.Default_Package_Name ("Trellis.Host"));
      Test ("binding: file name", "trellis-host_binding.ads",
            Leander.Bindings.File_Name ("Trellis.Host_Binding", "ads"));
   end Test_Package_Names;

   -------------------
   -- Test_Rejected --
   -------------------

   procedure Test_Rejected
     (Source   : String;
      Expected : String)
   is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      if Leander.Has_Errors (Handle.Load (Root & "bad/" & Source)) then
         Fail ("binding bad/" & Source, Expected,
               "the module did not compile");
      else
         declare
            Text : constant Leander.Bindings.Binding_Text :=
                     Leander.Bindings.Generate (Handle);
            pragma Unreferenced (Text);
         begin
            Fail ("binding bad/" & Source, Expected, "generated a binding");
         end;
      end if;
      Handle.Close;
   exception
      when E : Leander.Bindings.Binding_Error =>
         Test ("binding bad/" & Source, Expected,
               Ada.Exceptions.Exception_Message (E));
         Handle.Close;
      when E : others =>
         Error ("binding bad/" & Source,
                Ada.Exceptions.Exception_Information (E));
         Handle.Close;
   end Test_Rejected;

end Leander.Tests.Bindings;
