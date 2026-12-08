with Ada.Directories;
with Ada.Text_IO;

package body Leander.Tests.Reload is

   --  A host reloads a configuration by loading it into a new handle, and
   --  keeps the old handle if the new one fails (#194). The files are
   --  written here, so that each version is a new file as the module
   --  cache sees it: each differs in size from the one it replaces.

   Dir : constant String := "test_reload";

   Lib_1 : constant String :=
     "module Lib where" & ASCII.LF
     & "base :: Int" & ASCII.LF
     & "base = 10" & ASCII.LF;

   Lib_2 : constant String :=
     "module Lib where" & ASCII.LF
     & "base :: Int" & ASCII.LF
     & "base = 100" & ASCII.LF;

   Config_1 : constant String :=
     "module Config where" & ASCII.LF
     & "import Lib" & ASCII.LF
     & "data Mode = Tall | Wide" & ASCII.LF
     & "instance Show Mode where" & ASCII.LF
     & "  show Tall = ""tall""" & ASCII.LF
     & "  show Wide = ""wide""" & ASCII.LF
     & "mode :: Mode" & ASCII.LF
     & "mode = Tall" & ASCII.LF
     & "value :: Int" & ASCII.LF
     & "value = base + 1" & ASCII.LF;

   Config_2 : constant String :=
     "module Config where" & ASCII.LF
     & "import Lib" & ASCII.LF
     & "data Mode = Full | Tall | Wide" & ASCII.LF
     & "instance Show Mode where" & ASCII.LF
     & "  show Full = ""full""" & ASCII.LF
     & "  show Tall = ""tall""" & ASCII.LF
     & "  show Wide = ""wide""" & ASCII.LF
     & "mode :: Mode" & ASCII.LF
     & "mode = Full" & ASCII.LF
     & "value :: Int" & ASCII.LF
     & "value = base + 2" & ASCII.LF;

   Config_Broken : constant String :=
     "module Config where" & ASCII.LF
     & "import Lib" & ASCII.LF
     & "value :: Int" & ASCII.LF
     & "value = base + missing" & ASCII.LF;

   procedure Write_File (Name, Text : String);

   function Config return String
   is (Dir & "/Config.hs");

   function Value_Of
     (Handle     : Leander.Handle;
      Expression : String)
      return String;
   --  What Expression evaluates to in Handle, or why it failed.

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Old_Handle    : Leander.Handle := Leander.Create (256 * 1024);
      New_Handle    : Leander.Handle := Leander.Create (256 * 1024);
      Broken_Handle : Leander.Handle := Leander.Create (256 * 1024);
      Lib_Handle    : Leander.Handle := Leander.Create (256 * 1024);

      Mode_Length : constant String := "length (show mode)";
   begin
      if Ada.Directories.Exists (Dir) then
         Ada.Directories.Delete_Tree (Dir);
      end if;
      Ada.Directories.Create_Path (Dir);

      Old_Handle.Set_Echo (False);
      New_Handle.Set_Echo (False);
      Broken_Handle.Set_Echo (False);
      Lib_Handle.Set_Echo (False);

      Write_File ("Lib.hs", Lib_1);
      Write_File ("Config.hs", Config_1);
      Test ("reload: the first configuration loads",
            Pass => not Leander.Has_Errors (Old_Handle.Load (Config)));
      Test ("  value", "11", Value_Of (Old_Handle, "value"));
      Test ("  mode", "4", Value_Of (Old_Handle, Mode_Length));

      Write_File ("Config.hs", Config_2);
      Test ("reload: the changed configuration loads",
            Pass => not Leander.Has_Errors (New_Handle.Load (Config)));
      Test ("  its value", "12", Value_Of (New_Handle, "value"));
      Test ("  its mode", "4", Value_Of (New_Handle, Mode_Length));
      Test ("  its new constructor",
            "1", Value_Of (New_Handle,
                           "case mode of { Full -> 1; _ -> 0 }"));
      Test ("  the old handle's value", "11", Value_Of (Old_Handle, "value"));
      Test ("  the old handle's mode",
            "1", Value_Of (Old_Handle,
                           "case mode of { Tall -> 1; Wide -> 2 }"));

      Write_File ("Config.hs", Config_Broken);
      Test ("reload: a broken configuration is reported",
            Pass => Leander.Has_Errors (Broken_Handle.Load (Config)));
      Test ("  the old handle carries on",
            "11", Value_Of (Old_Handle, "value"));
      Test ("  and so does the newer one",
            "12", Value_Of (New_Handle, "value"));

      Write_File ("Config.hs", Config_2);
      Write_File ("Lib.hs", Lib_2);
      Test ("reload: a changed import reloads its importer",
            Pass => not Leander.Has_Errors (Lib_Handle.Load (Config)));
      Test ("  value", "102", Value_Of (Lib_Handle, "value"));
      Test ("  the handle before it", "12", Value_Of (New_Handle, "value"));

      Old_Handle.Close;
      New_Handle.Close;
      Broken_Handle.Close;
      Lib_Handle.Close;
      Ada.Directories.Delete_Tree (Dir);
   end Run_Tests;

   --------------
   -- Value_Of --
   --------------

   function Value_Of
     (Handle     : Leander.Handle;
      Expression : String)
      return String
   is
      Result : constant Leander.Outcome := Handle.Try_Evaluate (Expression);
   begin
      if Result.Succeeded then
         return Ada.Strings.Unbounded.To_String (Result.Value);
      else
         return Result.Kind'Image & ": "
           & Ada.Strings.Unbounded.To_String (Result.Message);
      end if;
   end Value_Of;

   ----------------
   -- Write_File --
   ----------------

   procedure Write_File (Name, Text : String) is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Dir & "/" & Name);
      Ada.Text_IO.Put (File, Text);
      Ada.Text_IO.Close (File);
   end Write_File;

end Leander.Tests.Reload;
