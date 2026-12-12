with Ada.Characters.Latin_1;
with Ada.Strings.Unbounded;

with Leander.Repl;

package body Leander.Tests.Repl is

   --  A REPL session driven as a host that reads its own lines drives it:
   --  what each line writes, what it returns, and what completes a word.

   use Ada.Strings.Unbounded;
   use all type Leander.Repl.Line_Result;

   LF : constant Character := Ada.Characters.Latin_1.LF;

   type Recorder is new Leander.Repl.Output_Interface with
      record
         Output : Unbounded_String;
         Errors : Unbounded_String;
         Calls  : Natural := 0;
      end record;

   overriding procedure Put
     (This  : in out Recorder;
      Text  : String;
      Error : Boolean);

   function Completions (Session : Leander.Repl.Session) return String;
   --  The session's completions, separated by spaces.

   function Has_Completion
     (Session : Leander.Repl.Session;
      Word    : String)
      return Boolean;

   procedure Test_Line
     (Session : in out Leander.Repl.Session;
      Line    : String;
      Result  : Leander.Repl.Line_Result;
      Output  : String;
      Errors  : String := "");
   --  Execute Line, and check what it returned and wrote. When Errors is
   --  not empty, the errors written need only begin with it.

   -----------------
   -- Completions --
   -----------------

   function Completions (Session : Leander.Repl.Session) return String is
      Result : Unbounded_String;
   begin
      for I in 1 .. Session.Completion_Count loop
         if I > 1 then
            Append (Result, ' ');
         end if;
         Append (Result, Session.Completion (I));
      end loop;
      return To_String (Result);
   end Completions;

   --------------------
   -- Has_Completion --
   --------------------

   function Has_Completion
     (Session : Leander.Repl.Session;
      Word    : String)
      return Boolean
   is
   begin
      for I in 1 .. Session.Completion_Count loop
         if Session.Completion (I) = Word then
            return True;
         end if;
      end loop;
      return False;
   end Has_Completion;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This  : in out Recorder;
      Text  : String;
      Error : Boolean)
   is
   begin
      This.Calls := This.Calls + 1;
      if Error then
         Append (This.Errors, Text);
      else
         Append (This.Output, Text);
      end if;
   end Put;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Session : Leander.Repl.Session;
   begin
      Session.Open (Core_Size => 256 * 1024, Timing => False);

      Test ("repl-prompt", "Prelude> ", Session.Prompt);

      Test_Line (Session, "1 + 2", Done, "3" & LF);
      Test_Line (Session, "", Done, "");
      Test_Line (Session, "   ", Done, "");
      Test_Line (Session, ":type map", Done,
                 "(a -> b) -> [a] -> [b]" & LF);
      Test_Line (Session, "putStrLn ""hi"" >> putStrLn ""there""", Done,
                 "hi" & LF & "there" & LF);
      Test_Line (Session, "putStr ""no newline""", Done, "no newline");
      Test_Line (Session, "return (20 + 1) :: IO Int", Done, "21" & LF);
      Test_Line (Session, "nosuchname", Failed, "",
                 "user input:1:1: unbound variable: nosuchname" & LF);
      Test_Line (Session, "head ([] :: [Int])", Failed, "");
      Test_Line (Session, ":type nosuchname", Failed, "",
                 "user input:1:1: unbound variable: nosuchname" & LF);
      Test_Line (Session, ":foo", Failed, "",
                 ":foo: unknown command" & LF);
      Test_Line (Session, "2 * 21", Done, "42" & LF);

      --  Lines go to the output a line at a time, not a character at a
      --  time.

      declare
         Output : Recorder;
         Result : Leander.Repl.Line_Result;
      begin
         Session.Execute ("mapM_ print [1, 2, 3]", Output, Result);
         Test ("repl-line-at-a-time", "3",
               Natural'Image (Output.Calls) (2 .. 2));
      end;

      Session.Complete ("fil", 3);
      Test ("repl-complete-start", "0",
            Natural'Image (Session.Completion_Start) (2 .. 2));
      Test ("repl-complete-filter", Has_Completion (Session, "filter"));
      Test ("repl-complete-prefix",
            (for all I in 1 .. Session.Completion_Count =>
                Session.Completion (I)'Length >= 3
                and then Session.Completion (I) (1 .. 3) = "fil"));

      Session.Complete ("map (+ 1) (fil [1]", 14);
      Test ("repl-complete-inner-start", "11",
            Natural'Image (Session.Completion_Start) (2 .. 3));
      Test ("repl-complete-inner", Has_Completion (Session, "filter"));

      Session.Complete ("foldr", 4);
      Test ("repl-complete-before-cursor",
            Has_Completion (Session, "foldl")
            and then Has_Completion (Session, "foldr"));

      Session.Complete ("", 0);
      Test ("repl-complete-empty", "", Completions (Session));

      Session.Complete ("1 + ", 4);
      Test ("repl-complete-no-word", "", Completions (Session));

      Session.Complete ("zzzz", 4);
      Test ("repl-complete-nothing", "", Completions (Session));

      Session.Complete (":t", 2);
      Test ("repl-complete-command", "type", Completions (Session));
      Test ("repl-complete-command-start", "1",
            Natural'Image (Session.Completion_Start) (2 .. 2));

      Session.Complete (":", 1);
      Test ("repl-complete-no-command", "", Completions (Session));

      Session.Complete (":r", 2);
      Test ("repl-complete-report", "report", Completions (Session));

      Session.Complete ("Tru", 3);
      Test ("repl-complete-constructor", "True", Completions (Session));

      Test_Line (Session, ":quit", Finished, "");
      Test_Line (Session, "1 + 2", Finished, "");
      Session.Close;

      declare
         Ended : Leander.Repl.Session;
      begin
         Ended.Open (Core_Size => 256 * 1024, Timing => False);
         Test_Line (Ended, "3 + 4", Done, "7" & LF);
         Ended.End_Of_Input;
         Test_Line (Ended, "1 + 2", Finished, "");
         Ended.Close;
      end;
   end Run_Tests;

   ---------------
   -- Test_Line --
   ---------------

   procedure Test_Line
     (Session : in out Leander.Repl.Session;
      Line    : String;
      Result  : Leander.Repl.Line_Result;
      Output  : String;
      Errors  : String := "")
   is
      Recorded : Recorder;
      Found    : Leander.Repl.Line_Result;
   begin
      Session.Execute (Line, Recorded, Found);
      Test ("repl-result: " & Line, Result'Image, Found'Image);
      Test ("repl-output: " & Line, Output, To_String (Recorded.Output));
      if Errors /= "" then
         Test ("repl-errors: " & Line, Errors,
               (if Length (Recorded.Errors) <= Errors'Length
                then To_String (Recorded.Errors)
                else Slice (Recorded.Errors, 1, Errors'Length)));
      elsif Result = Failed then
         Test ("repl-errors: " & Line, Length (Recorded.Errors) > 0);
      else
         Test ("repl-errors: " & Line, "", To_String (Recorded.Errors));
      end if;
   end Test_Line;

end Leander.Tests.Repl;
