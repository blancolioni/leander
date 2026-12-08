with Ada.Directories;
with Ada.Strings.Unbounded;

package body Leander.Tests.Diagnostics is

   use Ada.Strings.Unbounded;

   Test_Root : constant String :=
     "./share/leander/tests/integration/";

   procedure Check
     (Label    : String;
      Items    : Leander.Diagnostic_Array;
      Expected : String);
   --  Items, imaged and joined with " | ", are Expected.

   -----------
   -- Check --
   -----------

   procedure Check
     (Label    : String;
      Items    : Leander.Diagnostic_Array;
      Expected : String)
   is
      Found : Unbounded_String;
   begin
      for Item of Items loop
         if Found /= Null_Unbounded_String then
            Append (Found, " | ");
         end if;
         Append (Found, Leander.Image (Item));
      end loop;
      Test (Label, Expected, To_String (Found));
   end Check;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      --  Every result here is checked, so none is written as well.
      Handle.Set_Echo (False);

      Check ("diagnostics: a module with two mistakes",
             Handle.Load (Test_Root & "test_53_diagnostics.hs"),
             "test_53_diagnostics.hs:6:13: unbound variable: missingOne"
             & " | test_53_diagnostics.hs:9:14: unbound variable: "
             & "missingTwo");

      declare
         Items : constant Leander.Diagnostic_Array :=
                   Handle.Load (Test_Root & "test_53_diagnostics.hs");
      begin
         Test ("diagnostics: positions are data",
               Pass => Items'Length = 2
               and then Ada.Directories.Simple_Name
                          (To_String (Items (1).Position.File))
                        = "test_53_diagnostics.hs"
               and then Items (1).Position.Line = 6
               and then Items (1).Position.Column = 13
               and then not Items (1).Is_Warning
               and then Leander.Has_Errors (Items));
         if Items'Length > 0 then
            Test ("  the file is named in full",
                  Ada.Directories.Full_Name
                    (Test_Root & "test_53_diagnostics.hs"),
                  To_String (Items (1).Position.File));
         end if;
      end;

      Check ("diagnostics: a module that loads",
             Handle.Load (Test_Root & "test_52_failures.hs"), "");

      Test ("diagnostics: a missing module",
            Pass => Leander.Has_Errors
              (Handle.Load (Test_Root & "no_such_module.hs")));

      declare
         Result : constant Leander.Outcome :=
                    Handle.Try_Evaluate ("notDefinedAnywhere + 1");
      begin
         Test ("diagnostics: an expression that doesn't compile",
               Pass => not Result.Succeeded
               and then Result.Kind = Compile_Failure);
         Check ("  reports it once",
                Handle.Diagnostics,
                "user input:1:1: unbound variable: notDefinedAnywhere");
      end;

      Test ("diagnostics: then one that compiles",
            "3", Handle.Evaluate ("1 + 2"));
      Check ("  and reports nothing", Handle.Diagnostics, "");

      Handle.Close;
   end Run_Tests;

end Leander.Tests.Diagnostics;
