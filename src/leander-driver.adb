with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Text_IO;

with Leander.Bindings;
with Leander.Command_Line;
with Leander.Images;
with Leander.Parser;
with Leander.Repl;
with Leander.Run;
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

   --  --image-cache=DIR keeps the images of compiled modules in DIR, and
   --  builds modules from them later (rose#1571).
   Leander.Images.Set_Cache_Directory (Command_Line.Image_Cache);

   if Command_Line.Version then
      Ada.Text_IO.Put_Line ("Leander " & Leander.Version.Version_String);
      return;
   end if;

   if Command_Line.Evaluate /= "" then
      if not Leander.Run.Evaluate (Command_Line.Evaluate, Core_Size) then
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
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
   elsif Command_Line.Ada_Binding /= "" then
      begin
         Leander.Bindings.Write
           (Source_Path  => Command_Line.Ada_Binding,
            Package_Name => Command_Line.Package_Name,
            Directory    => Command_Line.Output_Directory,
            Core_Size    => Core_Size);
      exception
         when E : Leander.Bindings.Binding_Error =>
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error,
               "leander: " & Ada.Exceptions.Exception_Message (E));
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end;
   elsif Command_Line.Main /= "" then
      if not Leander.Run.Run_Main
        (Command_Line.Main, Core_Size, Command_Line.Report)
      then
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   else
      Leander.Repl.Start (Core_Size, Timing => Command_Line.Report);
   end if;
end Leander.Driver;
