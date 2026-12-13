with Ada.Characters.Latin_1;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Text_IO;

with Leander.Handles;

package body Leander.Repl is

   Line_Feed : constant Character := Ada.Characters.Latin_1.LF;

   type Command_Name is access constant String;

   Compile_Command : aliased constant String := "compile";
   Quit_Command    : aliased constant String := "quit";
   Report_Command  : aliased constant String := "report";
   Type_Command    : aliased constant String := "type";

   Commands : constant array (1 .. 4) of Command_Name :=
                [Compile_Command'Access, Quit_Command'Access,
                 Report_Command'Access, Type_Command'Access];
   --  What can follow the ':' that starts a line, for Complete.

   type Text_Output is new Output_Interface with null record;
   --  Standard output and standard error, for Start.

   overriding procedure Put
     (This  : in out Text_Output;
      Text  : String;
      Error : Boolean);

   procedure Flush (IO : in out Session_IO);
   --  Pass on what is pending.

   function Is_Name (Name : String) return Boolean;
   --  Whether Name is a variable or constructor someone could type,
   --  rather than an operator or one of Leander's own, such as an
   --  instance's dictionary.

   function Is_Word_Character (Ch : Character) return Boolean
   is (Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | ''' | '.');

   procedure Report_Diagnostics (This : in out Session);
   --  Write what the handle's last operation reported.

   procedure Run_Line
     (This   : in out Session;
      Line   : String;
      Result : out Line_Result);
   --  Execute, while This.IO writes to its output.

   function Starts_With (Text, Prefix : String) return Boolean
   is (Text'Length >= Prefix'Length
       and then Text (Text'First .. Text'First + Prefix'Length - 1)
       = Prefix);

   procedure Write
     (IO    : in out Session_IO;
      Text  : String;
      Error : Boolean);
   --  Write Text to the output, a line at a time.

   procedure Write
     (This  : in out Session;
      Text  : String;
      Error : Boolean := False);

   -----------
   -- Close --
   -----------

   procedure Close (This : in out Session) is
   begin
      This.Handle.Close;
   end Close;

   --------------
   -- Complete --
   --------------

   procedure Complete
     (This   : in out Session;
      Line   : String;
      Cursor : Natural)
   is
      Last  : constant Natural := Natural'Min (Cursor, Line'Length);
      Start : Natural := Last;

      procedure Add (Name : String);

      ---------
      -- Add --
      ---------

      procedure Add (Name : String) is
         Prefix : constant String :=
                    Line (Line'First + Start .. Line'First + Last - 1);
      begin
         if Is_Name (Name) and then Starts_With (Name, Prefix) then
            This.Completions.Append (Name);
         end if;
      end Add;

      package Sorting is new Word_Vectors.Generic_Sorting;

   begin
      This.Completions.Clear;

      while Start > 0
        and then Is_Word_Character (Line (Line'First + Start - 1))
      loop
         Start := Start - 1;
      end loop;

      This.Start := Start;

      if Start = Last then
         return;
      end if;

      if Start = 1 and then Line (Line'First) = ':' then
         for Command of Commands loop
            if Starts_With
              (Command.all, Line (Line'First + 1 .. Line'First + Last - 1))
            then
               This.Completions.Append (Command.all);
            end if;
         end loop;
      else
         This.Handle.H.Iterate_Names (Add'Access);
      end if;

      Sorting.Sort (This.Completions);

      declare
         Unique : Word_Vectors.Vector;
      begin
         for Name of This.Completions loop
            if Unique.Is_Empty or else Unique.Last_Element /= Name then
               Unique.Append (Name);
            end if;
         end loop;
         This.Completions := Unique;
      end;
   end Complete;

   ------------------
   -- End_Of_Input --
   ------------------

   procedure End_Of_Input (This : in out Session) is
   begin
      This.Ended := True;
   end End_Of_Input;

   -------------
   -- Execute --
   -------------

   procedure Execute
     (This   : in out Session;
      Line   : String;
      Output : in out Output_Interface'Class;
      Result : out Line_Result)
   is
   begin
      if This.Ended then
         Result := Finished;
         return;
      end if;

      This.IO.Output := Output'Unchecked_Access;
      Run_Line (This, Line, Result);
      Flush (This.IO);
      This.IO.Output := null;
   end Execute;

   -----------
   -- Flush --
   -----------

   procedure Flush (IO : in out Session_IO) is
   begin
      if Unbounded.Length (IO.Pending) > 0 then
         IO.Output.Put (Unbounded.To_String (IO.Pending), IO.Error);
         IO.Pending := Unbounded.Null_Unbounded_String;
      end if;
   end Flush;

   -------------
   -- Is_Name --
   -------------

   function Is_Name (Name : String) return Boolean is
   begin
      return Name'Length > 0
        and then Name (Name'First) in 'a' .. 'z' | 'A' .. 'Z' | '_'
        and then (for all Ch of Name => Is_Word_Character (Ch));
   end Is_Name;

   ----------
   -- Open --
   ----------

   procedure Open
     (This      : in out Session;
      Core_Size : Natural;
      Timing    : Boolean)
   is
   begin
      This.Handle := Leander.Create (Core_Size);
      This.Handle.Set_Timing (Timing);
      This.Handle.Set_Echo (False);
      This.Handle.H.Set_IO (This.IO'Unchecked_Access);
      This.Ended := False;
   end Open;

   ------------
   -- Prompt --
   ------------

   function Prompt (This : Session) return String is
   begin
      return This.Handle.Current_Environment & "> ";
   end Prompt;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This       : in out Session_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character)
   is
   begin
      if This.Output = null
        or else File_Index not in Leander.IO.Standard_Output
                                | Leander.IO.Standard_Error
      then
         Leander.IO.Local_IO_Type (This).Put (File_Index, Value);
      else
         Write
           (This,
            Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Encode ([Value]),
            Error => File_Index = Leander.IO.Standard_Error);
      end if;
   end Put;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This  : in out Text_Output;
      Text  : String;
      Error : Boolean)
   is
      pragma Unreferenced (This);
   begin
      if Error then
         Ada.Text_IO.Put (Ada.Text_IO.Standard_Error, Text);
      else
         Ada.Text_IO.Put (Text);
         Ada.Text_IO.Flush;
      end if;
   end Put;

   ------------------------
   -- Report_Diagnostics --
   ------------------------

   procedure Report_Diagnostics (This : in out Session) is
   begin
      for Item of This.Handle.Diagnostics loop
         Write (This, Leander.Image (Item) & Line_Feed, Error => True);
      end loop;
   end Report_Diagnostics;

   --------------
   -- Run_Line --
   --------------

   procedure Run_Line
     (This   : in out Session;
      Line   : String;
      Result : out Line_Result)
   is
      function Argument (Command : String) return String
      is (Line (Line'First + Command'Length .. Line'Last));
      --  What follows Command at the start of the line.

   begin
      Result := Done;

      if Line = ":quit" then
         This.Ended := True;
         Result := Finished;
      elsif Ada.Strings.Fixed.Trim (Line, Ada.Strings.Both) = "" then
         --  A blank line asks nothing.
         null;
      elsif Line (Line'First) = ':' then
         if Line = ":report" then
            This.Handle.Report;
         elsif Starts_With (Line, ":type ") then
            declare
               T : constant String :=
                     This.Handle.Infer_Type (Argument (":type "));
            begin
               if Leander.Has_Errors (This.Handle.Diagnostics) then
                  Report_Diagnostics (This);
                  Result := Failed;
               else
                  Write (This, T & Line_Feed);
               end if;
            end;
         elsif Starts_With (Line, ":compile ") then
            Write
              (This, This.Handle.Compile (Argument (":compile "))
               & Line_Feed);
         else
            Write (This, Line & ": unknown command" & Line_Feed,
                   Error => True);
            Result := Failed;
         end if;
      else
         declare
            use Ada.Strings.Unbounded;
            T      : constant String := This.Handle.Infer_Type (Line);
            Typed  : constant Boolean :=
                       not Leander.Has_Errors (This.Handle.Diagnostics);
            Is_IO  : constant Boolean :=
                       Ada.Strings.Fixed.Index (T, "IO") > 0;
            Outcome : Leander.Outcome;
         begin
            --  A line that doesn't type-check is reported as it is, and
            --  isn't compiled again to report it twice.
            if not Typed then
               Report_Diagnostics (This);
               Result := Failed;
               return;
            end if;

            Outcome :=
              This.Handle.Try_Execute
                (if Is_IO then Line else "print (" & Line & ")");

            if Outcome.Succeeded then
               Report_Diagnostics (This);
               if Is_IO and then T /= "IO ()" then
                  Write (This, To_String (Outcome.Value) & Line_Feed);
               end if;
            else
               Result := Failed;
               if Outcome.Kind = Leander.Compile_Failure then
                  Report_Diagnostics (This);
               else
                  --  After any failure, the handle carries on.
                  Write (This, To_String (Outcome.Message) & Line_Feed,
                         Error => True);
               end if;
            end if;
         end;
      end if;

   exception
      when Leander.Compile_Error =>
         Report_Diagnostics (This);
         Result := Failed;
      when E : others =>
         --  From :type or :compile, which raise.
         Write
           (This,
            Ada.Exceptions.Exception_Name (E) & ": "
            & Ada.Exceptions.Exception_Message (E) & Line_Feed,
            Error => True);
         Result := Failed;
   end Run_Line;

   -----------
   -- Start --
   -----------

   procedure Start
     (Core_Size : Natural;
      Timing    : Boolean)
   is
      use Ada.Text_IO;
      This   : Session;
      Output : Text_Output;
      Result : Line_Result;
   begin
      This.Open (Core_Size, Timing);
      loop
         Put (This.Prompt);
         Flush;

         --  The end of the input ends the session, as :quit does (#206).
         --  The newline leaves whatever comes next off the prompt's line.
         if End_Of_File then
            New_Line;
            exit;
         end if;

         This.Execute (Get_Line, Output, Result);
         exit when Result = Finished;
      end loop;
      This.Close;
   end Start;

   -----------
   -- Write --
   -----------

   procedure Write
     (IO    : in out Session_IO;
      Text  : String;
      Error : Boolean)
   is
   begin
      if Error /= IO.Error then
         Flush (IO);
         IO.Error := Error;
      end if;

      for Ch of Text loop
         Unbounded.Append (IO.Pending, Ch);
         if Ch = Line_Feed then
            Flush (IO);
         end if;
      end loop;
   end Write;

   -----------
   -- Write --
   -----------

   procedure Write
     (This  : in out Session;
      Text  : String;
      Error : Boolean := False)
   is
   begin
      Write (This.IO, Text, Error);
   end Write;

end Leander.Repl;
