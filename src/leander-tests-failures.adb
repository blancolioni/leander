with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

package body Leander.Tests.Failures is

   use Ada.Strings.Unbounded;

   Test_Root : constant String :=
     "./share/leander/tests/integration/";

   procedure Check_Failure
     (Handle   : Leander.Handle;
      Label    : String;
      Result   : Leander.Outcome;
      Kind     : Leander.Failure_Kind;
      Contains : String;
      Line     : Natural := 0);
   --  Result is a failure of the given kind, its message contains
   --  Contains, and it is at Line. Then Handle evaluates again.

   procedure Check_Value
     (Label    : String;
      Result   : Leander.Outcome;
      Expected : String);

   procedure Fail_Here (H : Leander.Handle'Class);
   --  A foreign function that raises, as a host's own code might.

   -------------------
   -- Check_Failure --
   -------------------

   procedure Check_Failure
     (Handle   : Leander.Handle;
      Label    : String;
      Result   : Leander.Outcome;
      Kind     : Leander.Failure_Kind;
      Contains : String;
      Line     : Natural := 0)
   is
   begin
      if Result.Succeeded then
         Fail (Label, Kind'Image, "the value " & To_String (Result.Value));
      elsif Result.Kind /= Kind then
         Fail (Label, Kind'Image,
               Result.Kind'Image & ": " & To_String (Result.Message));
      elsif Contains /= ""
        and then Ada.Strings.Fixed.Index
                   (To_String (Result.Message), Contains) = 0
      then
         Fail (Label, Contains, To_String (Result.Message));
      elsif Result.Position.Line /= Line then
         Fail (Label, "line" & Line'Image,
               "line" & Result.Position.Line'Image);
      else
         Test (Label, Pass => True);
      end if;

      Check_Value
        ("  then 6 * 7", Handle.Try_Evaluate ("6 * 7"), "42");
   end Check_Failure;

   -----------------
   -- Check_Value --
   -----------------

   procedure Check_Value
     (Label    : String;
      Result   : Leander.Outcome;
      Expected : String)
   is
   begin
      if Result.Succeeded then
         Test (Label, Expected, To_String (Result.Value));
      else
         Fail (Label, Expected,
               Result.Kind'Image & ": " & To_String (Result.Message));
      end if;
   end Check_Value;

   ---------------
   -- Fail_Here --
   ---------------

   procedure Fail_Here (H : Leander.Handle'Class) is
      pragma Unreferenced (H);
   begin
      raise Constraint_Error with "a host's own failure";
   end Fail_Here;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      Handle.Bind
        ("#testFails",
         [Leander.Integer_Type], Leander.Integer_Type,
         Fail_Here'Access);
      Handle.Load_Module (Test_Root & "test_52_failures.hs");

      Check_Failure
        (Handle, "failure: error", Handle.Try_Evaluate ("head []"),
         Error_Call, "Prelude.head: empty list");
      Check_Failure
        (Handle, "failure: error in IO",
         Handle.Try_Execute ("putStrLn (error ""stop"")"),
         Error_Call, "stop");
      Check_Failure
        (Handle, "failure: undefined",
         Handle.Try_Evaluate ("undefined :: Int"),
         Error_Call, "Prelude.undefined");
      --  A program's mistake, not a fault in Leander (#260).
      Check_Failure
        (Handle, "failure: division by zero",
         Handle.Try_Evaluate ("(1 :: Int) `div` 0"),
         Error_Call, "divide by zero");
      Check_Failure
        (Handle, "failure: an equation that matches nothing",
         Handle.Try_Evaluate ("firstOf []"),
         Match_Failure, "Non-exhaustive patterns in firstOf", Line => 6);
      Check_Failure
        (Handle, "failure: guards that all fail",
         Handle.Try_Evaluate ("sign 0"),
         Match_Failure, "Non-exhaustive guards in sign", Line => 9);
      Check_Failure
        (Handle, "failure: a case that matches nothing",
         Handle.Try_Evaluate ("case Nothing of { Just x -> x }"),
         Match_Failure, "Non-exhaustive patterns", Line => 1);
      Check_Failure
        (Handle, "failure: an IOError nothing catches",
         Handle.Try_Execute ("ioError (userError ""uncaught"")"),
         Uncaught_IO_Error, "user error (uncaught)");
      Check_Value
        ("failure: an IOError that is caught",
         Handle.Try_Execute
           ("catch (ioError (userError ""caught"")) (\e -> return 3)"),
         "3");
      Check_Failure
        (Handle, "failure: an expression that doesn't compile",
         Handle.Try_Evaluate ("notDefinedAnywhere + 1"),
         Compile_Failure, "");
      Check_Failure
        (Handle, "failure: a foreign function that raises",
         Handle.Try_Evaluate ("fails 1"),
         Internal_Error, "CONSTRAINT_ERROR: a host's own failure");

      Check_Value
        ("limits: countDown 1000",
         Handle.Try_Evaluate ("countDown 1000"), "0");
      Test ("limits: steps taken",
            Pass => Handle.Steps_Taken > 1000);

      Handle.Set_Step_Limit (10_000);
      Check_Failure
        (Handle, "limits: past the step limit",
         Handle.Try_Evaluate ("countDown 100000"),
         Step_Limit, "");
      Handle.Set_Step_Limit (0);
      Check_Value
        ("limits: no step limit",
         Handle.Try_Evaluate ("countDown 100000"), "0");

      Check_Failure
        (Handle, "limits: out of memory",
         Handle.Try_Evaluate
           ("let { xs = [1 .. 200000] } in sum xs + length xs"),
         Out_Of_Memory, "");

      Handle.Close;
   end Run_Tests;

end Leander.Tests.Failures;
