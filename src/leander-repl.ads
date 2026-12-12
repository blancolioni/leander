private with Ada.Containers.Indefinite_Vectors;
private with Ada.Strings.Unbounded;
private with Leander.IO;

package Leander.Repl is

   procedure Start
     (Core_Size : Natural;
      Timing    : Boolean);
   --  Read and evaluate lines until :quit or the end of the input. With
   --  Timing, :report prints how long evaluations and collections took.
   --  The lines are read from standard input, and run by a Session that
   --  writes to standard output and standard error.

   --  A Session runs the REPL's lines one at a time, for a host that reads
   --  them itself: a terminal that edits the line and completes names, a
   --  script, or a test.

   type Output_Interface is limited interface;
   --  Where a session writes what a line prints.

   procedure Put
     (This  : in out Output_Interface;
      Text  : String;
      Error : Boolean)
   is abstract;
   --  Text written by the line, in UTF-8: an error when Error, such as a
   --  diagnostic or what the program writes to standard error. Text is a
   --  whole line, ending with a line feed, except at the end of a line's
   --  output, which is passed on whether or not it ends one.

   type Line_Result is (Done, Failed, Finished);
   --  Done: the line ran. Failed: it didn't compile, or evaluating it
   --  failed, and what went wrong has been written as an error. Finished:
   --  the session is over, after :quit or End_Of_Input.

   type Session is tagged limited private;

   procedure Open
     (This      : in out Session;
      Core_Size : Natural;
      Timing    : Boolean);
   --  Start a session with a machine of Core_Size cells, in the Prelude.

   procedure Close (This : in out Session);

   function Prompt (This : Session) return String;
   --  What to show before the next line: the module's name and "> ".

   procedure Execute
     (This   : in out Session;
      Line   : String;
      Output : in out Output_Interface'Class;
      Result : out Line_Result);
   --  Run Line: an expression, which is evaluated and its value printed,
   --  or an IO action, which is run; or a command, :type EXPRESSION,
   --  :compile EXPRESSION, :report or :quit. A blank line does nothing.
   --  What Line prints goes to Output as it is printed, except :report,
   --  which prints the machine's statistics to standard output. A program
   --  that reads reads standard input.

   procedure End_Of_Input (This : in out Session);
   --  The input has ended: the next Execute returns Finished, as :quit
   --  does.

   procedure Complete
     (This   : in out Session;
      Line   : String;
      Cursor : Natural);
   --  Find the words that could replace the word before Cursor in Line,
   --  where Cursor counts the characters before it: the names in scope
   --  that begin with it, or the commands after a ':' that starts the
   --  line. A word that is empty has none. They are kept until the next
   --  Complete.

   function Completion_Start (This : Session) return Natural;
   --  The number of characters in Line before the word the completions
   --  replace.

   function Completion_Count (This : Session) return Natural;

   function Completion
     (This  : Session;
      Index : Positive)
      return String
     with Pre => Index <= This.Completion_Count;
   --  The completions in alphabetical order, each once.

private

   package Unbounded renames Ada.Strings.Unbounded;

   type Output_Access is access all Output_Interface'Class;

   type Session_IO is new Leander.IO.Local_IO_Type with
      record
         Output  : Output_Access;
         --  Where standard output and standard error go while a line
         --  runs. Between lines, they go where Local_IO_Type sends them.
         Pending : Unbounded.Unbounded_String;
         --  What has been written to Output's stream since the last line
         --  feed.
         Error   : Boolean := False;
         --  Which stream Pending was written to.
      end record;

   overriding procedure Put
     (This       : in out Session_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character);

   package Word_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   type Session is tagged limited
      record
         Handle      : Leander.Handle;
         IO          : aliased Session_IO;
         Ended       : Boolean := False;
         Start       : Natural := 0;
         Completions : Word_Vectors.Vector;
      end record;

   function Completion_Start (This : Session) return Natural
   is (This.Start);

   function Completion_Count (This : Session) return Natural
   is (Natural (This.Completions.Length));

   function Completion
     (This  : Session;
      Index : Positive)
      return String
   is (This.Completions.Element (Index));

end Leander.Repl;
