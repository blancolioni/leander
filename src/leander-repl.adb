with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

package body Leander.Repl is

   -----------
   -- Start --
   -----------

   procedure Start
     (Core_Size : Natural;
      Timing    : Boolean)
   is
      use Ada.Text_IO;
      Handle : Leander.Handle :=
                 Leander.Create (Core_Size);
   begin
      Handle.Set_Timing (Timing);
      loop
         Put (Handle.Current_Environment & "> ");
         Flush;

         --  The end of the input ends the session, as :quit does (#206).
         --  The newline leaves whatever comes next off the prompt's line.
         if End_Of_File then
            New_Line;
            exit;
         end if;

         declare
            Line : constant String := Get_Line;
         begin
            exit when Line = ":quit";
            if Line'Length = 0 then
               --  A blank line asks nothing.
               null;
            elsif Line (Line'First) = ':' then
               if Line = ":report" then
                  Handle.Report;
               elsif Line'Length > 6
                 and then Line (Line'First .. Line'First + 5) = ":type "
               then
                  Put_Line
                    (Handle.Infer_Type (Line (Line'First + 6 .. Line'Last)));
               elsif Line'Length > 9
                 and then Line (Line'First .. Line'First + 8) = ":compile "
               then
                  Put_Line
                    (Handle.Compile (Line (Line'First + 9 .. Line'Last)));
               --  elsif Line = ":trace" then
               --     Handle.Trace (True);
               else
                  Put_Line (Standard_Error, "Unimplemented");
               end if;
            else
               declare
                  use Ada.Strings.Unbounded;
                  T      : constant String := Handle.Infer_Type (Line);
                  Typed  : constant Boolean :=
                             not Leander.Has_Errors (Handle.Diagnostics);
                  Is_IO  : constant Boolean :=
                             Ada.Strings.Fixed.Index (T, "IO") > 0;
                  Result : constant Leander.Outcome :=
                             (if not Typed
                              then (Succeeded => False,
                                    Kind      => Leander.Compile_Failure,
                                    others    => <>)
                              else Handle.Try_Execute
                                (if Is_IO then Line
                                 else "print (" & Line & ")"));
               begin
                  --  A line that doesn't type-check has been reported, and
                  --  isn't compiled again to report it twice.
                  if Result.Succeeded then
                     if Is_IO and then T /= "IO ()" then
                        Put_Line (To_String (Result.Value));
                     end if;
                  elsif Result.Kind /= Leander.Compile_Failure then
                     --  A compile failure has been reported already. After
                     --  any failure, the handle carries on.
                     Put_Line (Standard_Error, To_String (Result.Message));
                  end if;
               end;
            end if;
         exception
            when Leander.Compile_Error =>
               --  Already reported; carry on with the next line.
               null;
            when E : others =>
               --  From :type or :compile, which raise.
               Put_Line
                 (Standard_Error,
                  Ada.Exceptions.Exception_Name (E) & ": "
                  & Ada.Exceptions.Exception_Message (E));
         end;
      end loop;
      Handle.Close;

   end Start;

end Leander.Repl;
