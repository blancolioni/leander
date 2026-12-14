with Ada.Strings.Unbounded;

limited with Leander.Handles;
private with Ada.Exceptions;
private with Ada.Finalization;
private with Skit;

package Leander is

   type User_Data_Interface is limited interface;

   type Handle is tagged private;

   Runtime_Error : exception;
   --  Raised by Evaluate and Execute when the program fails: it calls
   --  error, a value matches none of its alternatives, or an IOError
   --  reaches runIO uncaught.  The message is the program's own: what
   --  error was given, or where the match failed.  Try_Evaluate and
   --  Try_Execute return these failures, and every other, as values.

   Compile_Error : exception;
   --  Raised by Compile, Evaluate and Execute when the expression does not
   --  type-check, or is rejected for not matching a signature.  The errors
   --  have already been reported where they were found, and nothing has
   --  been run.

   function Create
     (Size      : Natural := 64 * 1024;
      User_Data : access User_Data_Interface'Class := null)
      return Handle;

   function User_Data
     (This : Handle'Class)
      return access User_Data_Interface'Class;

   function Current_Environment
     (This : Handle'Class)
      return String;

   function Compile
     (This       : Handle'Class;
      Expression : String)
      return String;

   function Evaluate
     (This       : Handle'Class;
      Expression : String)
      return String;

   procedure Execute
     (This      : Handle'Class;
      Statement : String);

   --  A host that runs code it does not control, such as a user's
   --  configuration, needs every failure as a value, and the handle
   --  usable afterwards (#194).

   type Failure_Kind is
     (Error_Call,
      --  The program called error, or a Prelude function that fails, such
      --  as head on an empty list.
      Match_Failure,
      --  A value matched none of a function's, case's or lambda's
      --  alternatives, or none of an equation's guards held.
      Uncaught_IO_Error,
      --  An IO action failed with an IOError that nothing caught.
      Step_Limit,
      --  The evaluation took more steps than Set_Step_Limit allows.
      Out_Of_Memory,
      --  The evaluation needed more cells than the handle's core holds,
      --  or left fewer free than Set_Minimum_Free asks for.
      Compile_Failure,
      --  The expression did not compile. Its errors have been reported
      --  where they were found, and nothing ran.
      Internal_Error);
      --  Anything else, such as an exception from a bound foreign
      --  function, or a fault in Leander. The message names the exception.

   type Source_Position is
      record
         File   : Ada.Strings.Unbounded.Unbounded_String;
         Line   : Natural := 0;
         Column : Natural := 0;
      end record;
   --  Line is 0 when there is no position.

   No_Position : constant Source_Position :=
                   (Ada.Strings.Unbounded.Null_Unbounded_String, 0, 0);

   type Outcome (Succeeded : Boolean := True) is
      record
         case Succeeded is
            when True =>
               Value : Ada.Strings.Unbounded.Unbounded_String;
               --  The result, as Evaluate returns it.
            when False =>
               Kind     : Failure_Kind := Internal_Error;
               Message  : Ada.Strings.Unbounded.Unbounded_String;
               --  As Evaluate raises it: a failed match's message begins
               --  with where it failed.
               Position : Source_Position;
               --  Where a Match_Failure failed, when its alternatives have
               --  a source position.
         end case;
      end record;

   function Try_Evaluate
     (This       : Handle'Class;
      Expression : String)
      return Outcome;
   --  Evaluate Expression, and return its value or why it failed. Raises
   --  nothing, and the handle can evaluate again either way.

   function Try_Execute
     (This      : Handle'Class;
      Statement : String)
      return Outcome;
   --  Run the IO action Statement, as Execute does, and return its result
   --  or why it failed. Raises nothing.

   type Step_Count is mod 2 ** 64;

   procedure Set_Step_Limit
     (This  : Handle'Class;
      Steps : Step_Count);
   --  Let each evaluation take at most Steps steps of the machine, or any
   --  number if Steps is 0, the default. Passing the limit is a Step_Limit
   --  failure; Evaluate and Execute raise Skit.Step_Limit_Exceeded.

   procedure Set_Minimum_Free
     (This    : Handle'Class;
      Percent : Natural)
     with Pre => Percent <= 100;
   --  Fail an evaluation, as Out_Of_Memory, when a collection leaves less
   --  than Percent of the core free, rather than let it collect more and
   --  more often. With 0, the default, only a full core fails. Evaluate
   --  and Execute raise Skit.Memory_Exhausted.

   function Steps_Taken
     (This : Handle'Class)
      return Step_Count;
   --  The steps the last evaluation took, whether or not it completed: a
   --  measure for choosing a step limit.

   function Infer_Type
     (This       : Handle'Class;
      Expression : String)
      return String;

   procedure Load_Module
     (This        : Handle'Class;
      Path        : String;
      From_Source : Boolean := False);
   --  Load the module at Path and make it the handle's. A module with an
   --  image for its source as it is now is built from the image, unless
   --  From_Source says to compile it (#167).

   type Diagnostic is
      record
         Position   : Source_Position;
         Message    : Ada.Strings.Unbounded.Unbounded_String;
         Is_Warning : Boolean := False;
      end record;
   --  Something Leander reports about a program: an error, unless it is a
   --  warning. Position.Line is 0 when it has no position.

   type Diagnostic_Array is array (Positive range <>) of Diagnostic;

   function Image (Item : Diagnostic) return String;
   --  "file:line:column: message", as Leander writes it to standard
   --  error, with the file's simple name.

   function Has_Errors (Items : Diagnostic_Array) return Boolean
   is (for some Item of Items => not Item.Is_Warning);

   function Load
     (This : Handle'Class;
      Path : String)
      return Diagnostic_Array;
   --  Load the module at Path, as Load_Module does, and return what was
   --  reported, each diagnostic once. Raises nothing: a module that can't
   --  be loaded at all is one more error. Use the module only if
   --  Has_Errors is false.

   function Supply
     (This   : Handle'Class;
      Text   : String;
      Origin : String)
      return String;
   --  Make Text a module's source, to load with Load_Supplied and to
   --  import by the module's name, in place of any file of that name
   --  (#280). Returns the module's name, from its header, or "" if Text
   --  has no module header, when nothing is supplied. Supplying a module
   --  again replaces its text: the next load of it, or of a module that
   --  imports it, compiles it again, and a handle that has it already
   --  keeps the old one. Origin names the source in diagnostics, such as
   --  the name the host keeps it under. Supplied sources are the
   --  process's, as loaded modules are, so every handle sees them.

   function Load_Supplied
     (This   : Handle'Class;
      Module : String)
      return Diagnostic_Array;
   --  As Load, for the module whose source was supplied. One error if no
   --  source is supplied for Module.

   procedure Withdraw
     (This   : Handle'Class;
      Module : String);
   --  Forget the source supplied for Module, if there is one. A module
   --  that imports it no longer finds it, unless there is a file of its
   --  name.

   procedure Withdraw_All (This : Handle'Class);
   --  Forget every supplied source.

   function Diagnostics
     (This : Handle'Class)
      return Diagnostic_Array;
   --  What This reported during its last Load, Load_Module, Compile,
   --  Evaluate, Execute or Infer_Type, or Try_ form: for a
   --  Compile_Failure, why it failed.

   procedure Set_Echo
     (This : Handle'Class;
      Echo : Boolean);
   --  Whether This also writes each diagnostic to standard error as it is
   --  found, as it does by default. A host that shows diagnostics its own
   --  way turns this off.

   procedure Clear_Errors;
   function Had_Errors return Boolean;
   --  Whether anything has been reported since the last Clear_Errors,
   --  with a source position or without one, by any handle. Sticky and
   --  process-global, so clearing before each load is not optional. Load
   --  and Has_Errors answer the same question for one handle.

   procedure Dump_Module
     (This        : Handle'Class;
      Path        : String;
      Source_Path : String;
      Module_Name : String := "module");
   --  Write the current module to the image at Path. Source_Path is the
   --  file it was compiled from: the image records it, and is loaded only
   --  for that file as it is now, and for the modules it imports as they
   --  are now. The module must have been compiled (Load_Module's
   --  From_Source), not built from its own image.

   procedure Cache_Images (This : Handle'Class);
   --  Write to the image cache (Leander.Images.Set_Cache_Directory) the
   --  image of each loaded module that had to be compiled, so that a later
   --  process builds it from the image. Does nothing if there is no cache,
   --  and raises nothing: a module whose image can't be written is
   --  compiled again next time. The handle's module is as it was.

   procedure Set_Timing
     (This    : Handle'Class;
      Enabled : Boolean);
   --  Whether evaluations and collections are timed, for Report. Off by
   --  default: with it off, nothing reads the clock.

   procedure Report
     (This : Handle'Class);
   --  Print the machine's statistics. The times are printed only when
   --  timing is on.

   procedure Close (This : in out Handle'Class);

   type Foreign_Type is private;

   function Boolean_Type return Foreign_Type;
   function Integer_Type return Foreign_Type;
   function String_Type return Foreign_Type;

   type Foreign_Type_Array is array (Positive range <>) of Foreign_Type;

   type Slot_Index is range 1 .. 16;

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : Boolean);

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return Boolean;

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : String);

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return String;

   procedure Set_Slot
     (This  : Handle'Class;
      Slot  : Slot_Index;
      Value : Integer);

   function Get_Slot
     (This : Handle'Class;
      Slot : Slot_Index)
      return Integer;

   type Foreign_Function_Evaluator is access
     procedure (H : Handle'Class);

   procedure Bind
     (This           : Handle'Class;
      Name           : String;
      Argument_Types : Foreign_Type_Array;
      Result_Type    : Foreign_Type;
      Eval           : Foreign_Function_Evaluator);

   procedure Bind
     (This           : Handle'Class;
      Name           : String;
      Argument_Types : Foreign_Type_Array;
      Result_Types   : Foreign_Type_Array;
      Eval           : Foreign_Function_Evaluator);

private

   Match_Failure_Mark : constant := -1;
   IO_Failure_Mark    : constant := -2;
   --  Codes no Char has. Passed to #errorChar ahead of a message, they
   --  say what kind of failure it is: the alternatives compiler marks a
   --  failed match, and the Prelude's runIO an uncaught IOError, which
   --  writes -2 itself. A guard's failure is built as a call of error,
   --  and marks itself with a NUL as its message's first character.

   type Handle_Reference is access all Leander.Handles.Instance'Class;

   type Handle is tagged
      record
         H : Handle_Reference;
      end record;

   type Foreign_Type_Class is
     (Unit_Type, Boolean_Type, Integer_Type, String_Type);

   type Foreign_Type (Class : Foreign_Type_Class := Unit_Type) is
      record
         null;
      end record;

   function Boolean_Type return Foreign_Type
   is (Class => Boolean_Type);

   function Integer_Type return Foreign_Type
   is (Class => Integer_Type);

   function String_Type return Foreign_Type
   is (Class => String_Type);

   type Collection (H : Handle_Reference) is
     new Ada.Finalization.Limited_Controlled with null record;
   --  While one exists, what is reported is collected for H's
   --  Diagnostics. Each operation declares one first, so that it covers
   --  all of the operation, however it ends: in this package's body, and
   --  Leander.Calls.

   overriding procedure Initialize (This : in out Collection);
   overriding procedure Finalize (This : in out Collection);

   function Failure_Of
     (This       : Handle'Class;
      Occurrence : Ada.Exceptions.Exception_Occurrence)
      return Outcome;
   --  What a failed evaluation raised, as a failure: for Try_Evaluate,
   --  Try_Execute and Leander.Calls.Try_Call.

   type Binding_Instance (Argument_Count : Natural;
                          Result_Count   : Positive)
   is new Skit.Primitive_Evaluator_Interface with
      record
         Eval      : Foreign_Function_Evaluator;
         Arg_Types : Foreign_Type_Array (1 .. Argument_Count);
         Res_Types : Foreign_Type_Array (1 .. Result_Count);
      end record;

   overriding function Argument_Count
     (This : Binding_Instance)
      return Natural
   is (This.Argument_Count);

   overriding function Argument_Modes
     (This : Binding_Instance)
      return Skit.Argument_Mode_Array;

   overriding function Evaluate
     (This      : Binding_Instance;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Skit.Object_Array)
      return Skit.Object;

end Leander;
