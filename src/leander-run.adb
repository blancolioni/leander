with Ada.Exceptions;
with Ada.Text_IO;

package body Leander.Run is

   --------------
   -- Evaluate --
   --------------

   function Evaluate
     (Expression : String;
      Core_Size  : Natural)
      return Boolean
   is
      H : Leander.Handle := Leander.Create (Core_Size);
   begin
      declare
         Result : constant String := H.Evaluate (Expression);
      begin
         if Result /= "I" then
            Ada.Text_IO.Put_Line (Result);
         end if;
      end;
      H.Close;
      return True;
   exception
      when Leander.Compile_Error =>
         --  Already reported.
         H.Close;
         return False;
      when E : Leander.Runtime_Error =>
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            Ada.Exceptions.Exception_Message (E));
         H.Close;
         return False;
   end Evaluate;

   --------------
   -- Run_Main --
   --------------

   function Run_Main
     (Path      : String;
      Core_Size : Natural;
      Report    : Boolean := False)
      return Boolean
   is
      H : Leander.Handle := Leander.Create (Core_Size);
   begin
      --  Timing reads the clock on every evaluation, so it is on only
      --  when the times will be printed.
      H.Set_Timing (Report);

      --  A module that was reported as wrong is not run: its main may not
      --  even have been parsed (issue #113).
      if Leander.Has_Errors (H.Load (Path)) then
         H.Close;
         return False;
      end if;

      --  Before main runs, so that a main that fails still leaves the
      --  images of what compiled.
      H.Cache_Images;

      H.Execute ("main");
      if Report then
         H.Report;
      end if;

      H.Close;
      return True;
   exception
      when Leander.Compile_Error =>
         --  Already reported.
         H.Close;
         return False;
      when E : Leander.Runtime_Error =>
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error,
            Ada.Exceptions.Exception_Message (E));
         H.Close;
         return False;
   end Run_Main;

end Leander.Run;
