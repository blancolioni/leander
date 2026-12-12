with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Text_IO;

with Leander.Command_Line;
with Leander.Parser;
with Leander.Repl;
with Leander.Tests;
with Leander.Version;

procedure Leander.Driver is
   Core_Size : constant Natural := Command_Line.Core_Size * 1024;
begin

   --  Push the -i directories into the parser before anything can load a
   --  module, so that an imported module resolves against them. The parser
   --  keeps its own list rather than reading the command line itself,
   --  which is what lets the resolver be tested directly.
   Command_Line.Iterate_Include_Paths (Leander.Parser.Add_Include_Path'Access);

   if Command_Line.Version then
      Ada.Text_IO.Put_Line ("Leander " & Leander.Version.Version_String);
      return;
   end if;

   if Command_Line.Evaluate /= "" then
      declare
         H : Leander.Handle := Leander.Create (Core_Size);
      begin
         declare
            Result : constant String :=
                       H.Evaluate (Command_Line.Evaluate);
         begin
            if Result /= "I" then
               Ada.Text_IO.Put_Line (Result);
            end if;
         end;
         H.Close;
      exception
         when Leander.Compile_Error =>
            --  Already reported.
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            H.Close;
         when E : Leander.Runtime_Error =>
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error,
               Ada.Exceptions.Exception_Message (E));
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            H.Close;
      end;
   elsif Command_Line.Self_Test then
      Leander.Tests.Run_Tests;
   elsif Command_Line.Precompile /= "" then
      declare
         Source_Path : constant String := Command_Line.Precompile;
         Module_Name : constant String :=
                         Ada.Directories.Base_Name (Source_Path);
         Image_Path  : constant String :=
                         Ada.Directories.Compose
                           (Ada.Directories.Containing_Directory
                              (Ada.Directories.Full_Name (Source_Path)),
                            Module_Name, "skix");
         H : Leander.Handle := Leander.Create (Core_Size);
      begin
         --  Compiled, even if it has an image already: an image can't be
         --  written from one.
         H.Load_Module (Source_Path, From_Source => True);
         H.Dump_Module (Image_Path, Source_Path, H.Current_Environment);
         Ada.Text_IO.Put_Line ("Wrote " & Image_Path);
         H.Close;
      end;
   elsif Command_Line.Main /= "" then
      declare
         H : Leander.Handle := Leander.Create (Core_Size);
      begin
         --  Timing reads the clock on every evaluation, so it is on only
         --  when the times will be printed.
         H.Set_Timing (Command_Line.Report);

         --  A module that was reported as wrong is not run: its main may
         --  not even have been parsed (issue #113).
         if Leander.Has_Errors (H.Load (Command_Line.Main)) then
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
         else
            H.Execute ("main");
            if Command_Line.Report then
               H.Report;
            end if;
         end if;

         H.Close;
      exception
         when Leander.Compile_Error =>
            --  Already reported.
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            H.Close;
         when E : Leander.Runtime_Error =>
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error,
               Ada.Exceptions.Exception_Message (E));
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
            H.Close;
      end;
   else
      Leander.Repl.Start (Core_Size, Timing => Command_Line.Report);
   end if;
end Leander.Driver;
