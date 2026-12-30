with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Leander.Handles;
with Leander.IO;
with Leander.Parser;
with Leander.Syntax;
with Skit;

package body Leander.Tests.Integration is

   Test_Root : constant String :=
     "./share/leander/tests/integration/";

   Modules_Root : constant String := Test_Root & "modules/";
   --  The multi-module fixtures live in their own directory because an
   --  import resolves against the importing file's directory first, which
   --  needs a directory that is not shared with unrelated fixtures.

   procedure Test_Eval
     (Expression     : String;
      Expected_Type  : String;
      Expected_Value : String;
      Handle         : Leander.Handle);

   procedure Test_Rejected
     (Expression : String;
      Handle     : Leander.Handle);

   procedure Test_Runtime_Error
     (Label       : String;
      Expression  : String;
      Expected    : String;
      Module_Path : String := "";
      Action      : Boolean := False);

   procedure Test_Output
     (Label       : String;
      Module_Path : String;
      Expected    : String;
      Input       : String := "";
      Trace       : Boolean := False);
   --  Run the module's main with Input as its standard input and its
   --  output recorded, and compare what it wrote with Expected. A runtime
   --  error is allowed: what matters is the output that came before it.
   --  The integration suite cannot otherwise see what a program prints.
   --  With Trace, Expected is the reads and the writes interleaved: each
   --  character read appears as <c>, and the end of input as <>, among
   --  the characters written -- which shows whether output came as the
   --  input was read, or only after all of it.
   --  Evaluating Expression, in Module_Path if given, must raise
   --  Runtime_Error with a message that contains Expected.  With Action,
   --  Expression is an IO action, and it is run instead.
   --  Expression must fail to compile: Evaluate raises Compile_Error and
   --  runs nothing, and the handle still evaluates afterwards.

   procedure Test_Module
     (Label          : String;
      Module_Path    : String;
      Expression     : String;
      Expected_Value : String;
      Handle         : Leander.Handle);

   procedure Test_Module_Action
     (Label          : String;
      Module_Path    : String;
      Statement      : String;
      Expected_Value : String;
      Handle         : Leander.Handle);
   --  As Test_Module, but Statement is an IO action, run as the driver
   --  runs a program's main, and Expected_Value is its result.

   function Run_Action
     (Handle    : Leander.Handle'Class;
      Statement : String)
      return String;
   --  Run the IO action Statement, and return its result.  A failure
   --  raises Program_Error with its message.  The Prelude does not export
   --  runIO (#256), so this is how a test runs an action.

   ---------------
   -- Test_Eval --
   ---------------

   procedure Test_Eval
     (Expression     : String;
      Expected_Type  : String;
      Expected_Value : String;
      Handle         : Leander.Handle)
   is
      pragma Unreferenced (Expected_Type);
   begin
      --  Evaluated here rather than in a declaration, so that a failure
      --  reaches the handler below and fails this case alone, instead of
      --  escaping it and ending the run.
      declare
         Value : constant String := Handle.Evaluate (Expression);
      begin
         Test (Expression,
               Expected_Value,
               Value);
      end;
   exception
      when E : others =>
         Error (Expression,
                Ada.Exceptions.Exception_Message (E));
   end Test_Eval;

   -------------------
   -- Test_Rejected --
   -------------------

   procedure Test_Rejected
     (Expression : String;
      Handle     : Leander.Handle)
   is
      Label : constant String := "rejected: " & Expression;
   begin
      declare
         Value : constant String := Handle.Evaluate (Expression);
      begin
         Fail (Label, "Compile_Error", Value);
         return;
      end;
   exception
      when Leander.Compile_Error =>
         --  Rejected without running anything; the handle must still work.
         declare
            Value : constant String := Handle.Evaluate ("1 + 2");
         begin
            Test (Label, "3", Value);
         end;
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
   end Test_Rejected;

   ------------------------
   -- Test_Runtime_Error --
   ------------------------

   --  Recording_IO stands in for the terminal: what a program writes to
   --  standard output or error goes to Recorded, and what it reads comes
   --  from Pending.  Traced has both, in the order they happened.  Files
   --  are real, through Local_IO_Type.

   type Recording_IO is new Leander.IO.Local_IO_Type with null record;

   overriding procedure Put
     (This       : in out Recording_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character);

   overriding function Get
     (This       : in out Recording_IO;
      File_Index : Natural)
      return Integer;

   Recorded : Ada.Strings.Unbounded.Unbounded_String;
   Traced   : Ada.Strings.Unbounded.Unbounded_String;
   Pending  : Ada.Strings.Unbounded.Unbounded_String;
   Recorder : aliased Recording_IO;

   ---------
   -- Get --
   ---------

   overriding function Get
     (This       : in out Recording_IO;
      File_Index : Natural)
      return Integer
   is
      use Ada.Strings.Unbounded;
   begin
      if File_Index /= Leander.IO.Standard_Input then
         return Leander.IO.Local_IO_Type (This).Get (File_Index);
      elsif Length (Pending) = 0 then
         Append (Traced, "<>");
         return Leander.IO.End_Of_Input;
      else
         declare
            Ch : constant Character := Element (Pending, 1);
         begin
            Delete (Pending, 1, 1);
            Append (Traced, "<" & Ch & ">");
            return Character'Pos (Ch);
         end;
      end if;
   end Get;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This       : in out Recording_IO;
      File_Index : Natural;
      Value      : Wide_Wide_Character)
   is
      Ch : constant Character :=
             Character'Val (Wide_Wide_Character'Pos (Value) mod 256);
   begin
      if File_Index in Leander.IO.Standard_Output
                     | Leander.IO.Standard_Error
      then
         Ada.Strings.Unbounded.Append (Recorded, Ch);
         Ada.Strings.Unbounded.Append (Traced, Ch);
      else
         Leander.IO.Local_IO_Type (This).Put (File_Index, Value);
      end if;
   end Put;

   -----------------
   -- Test_Output --
   -----------------

   procedure Test_Output
     (Label       : String;
      Module_Path : String;
      Expected    : String;
      Input       : String := "";
      Trace       : Boolean := False)
   is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      Recorded := Ada.Strings.Unbounded.Null_Unbounded_String;
      Traced := Ada.Strings.Unbounded.Null_Unbounded_String;
      Pending := Ada.Strings.Unbounded.To_Unbounded_String (Input);
      Handle.H.Set_IO (Recorder'Access);
      Handle.Load_Module (Module_Path);
      begin
         Handle.Execute ("main");
      exception
         when Leander.Runtime_Error =>
            null;
      end;

      declare
         Written : constant String :=
                     Ada.Strings.Unbounded.To_String
                       (if Trace then Traced else Recorded);
      begin
         if Written = Expected then
            Test (Label, Pass => True);
         else
            Fail (Label, Expected, Written);
         end if;
      end;
      Handle.Close;
   exception
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
   end Test_Output;

   ------------------------
   -- Test_Runtime_Error --
   ------------------------

   procedure Test_Runtime_Error
     (Label       : String;
      Expression  : String;
      Expected    : String;
      Module_Path : String := "";
      Action      : Boolean := False)
   is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin
      if Module_Path /= "" then
         Handle.Load_Module (Module_Path);
      end if;
      if Action then
         Handle.Execute (Expression);
         Fail (Label, "Runtime_Error", "no error");
      else
         declare
            Value : constant String := Handle.Evaluate (Expression);
         begin
            Fail (Label, "Runtime_Error", Value);
         end;
      end if;
      Handle.Close;
   exception
      when E : Leander.Runtime_Error =>
         declare
            Message : constant String := Ada.Exceptions.Exception_Message (E);
            Found   : constant Boolean :=
                        (for some I in Message'First
                           .. Message'Last - Expected'Length + 1 =>
                             Message (I .. I + Expected'Length - 1)
                               = Expected);
         begin
            if not Found then
               Fail (Label, Expected, Message);
            else
               Test (Label, Pass => True);
            end if;
         end;
         Handle.Close;
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
         Handle.Close;
   end Test_Runtime_Error;

   -----------------
   -- Test_Module --
   -----------------

   procedure Test_Module
     (Label          : String;
      Module_Path    : String;
      Expression     : String;
      Expected_Value : String;
      Handle         : Leander.Handle)
   is
   begin
      Handle.Load_Module (Module_Path);
      declare
         Value : constant String :=
                   Handle.Evaluate (Expression);
      begin
         Test (Label,
               Expected_Value, Value);
      end;
   exception
      when E : others =>
         Error (Label,
                Ada.Exceptions.Exception_Message (E));
   end Test_Module;

   ------------------------
   -- Test_Module_Action --
   ------------------------

   procedure Test_Module_Action
     (Label          : String;
      Module_Path    : String;
      Statement      : String;
      Expected_Value : String;
      Handle         : Leander.Handle)
   is
   begin
      Handle.Load_Module (Module_Path);
      Test (Label, Expected_Value, Run_Action (Handle, Statement));
   exception
      when E : others =>
         Error (Label,
                Ada.Exceptions.Exception_Message (E));
   end Test_Module_Action;

   ----------------
   -- Run_Action --
   ----------------

   function Run_Action
     (Handle    : Leander.Handle'Class;
      Statement : String)
      return String
   is
      use Ada.Strings.Unbounded;
      Result : constant Leander.Outcome := Handle.Try_Execute (Statement);
   begin
      if Result.Succeeded then
         return To_String (Result.Value);
      else
         raise Program_Error with To_String (Result.Message);
      end if;
   end Run_Action;

   -----------------------
   -- Test_Module_Clean --
   -----------------------

   procedure Test_Module_Clean
     (Label       : String;
      Module_Path : String)
   is
      H : Leander.Handle := Leander.Create (256 * 1024);
   begin
      Test (Label, not Leander.Has_Errors (H.Load (Module_Path)));
      H.Close;
   exception
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
   end Test_Module_Clean;

   -------------------------
   -- Test_Module_Reports --
   -------------------------

   procedure Test_Module_Reports
     (Label       : String;
      Module_Path : String;
      Only        : String := "")
   is
      H : Leander.Handle := Leander.Create (256 * 1024);
   begin
      --  As Test_Module_Fails, but the module has to be rejected with a
      --  reported error: an exception on the way is a test error, not a
      --  rejection.  With Only, that error is the only one, and Only is
      --  its image: where it is reported matters, and nothing else may
      --  be blamed for it (#157).
      H.Load_Module (Module_Path);
      if Only = "" then
         Test (Label, Leander.Has_Errors (H.Diagnostics));
      else
         declare
            use Ada.Strings.Unbounded;
            Found : Unbounded_String;
         begin
            for D of H.Diagnostics loop
               if not D.Is_Warning then
                  if Length (Found) > 0 then
                     Append (Found, " | ");
                  end if;
                  Append (Found, Leander.Image (D));
               end if;
            end loop;
            Test (Label, Only, To_String (Found));
         end;
      end if;
      H.Close;
   exception
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
   end Test_Module_Reports;

   -----------------------
   -- Test_Module_Fails --
   -----------------------

   procedure Test_Module_Fails
     (Label       : String;
      Module_Path : String)
   is
      H : Leander.Handle := Leander.Create (256 * 1024);
   begin
      --  Load reports a module it refuses outright as an error too.
      Test (Label, Leander.Has_Errors (H.Load (Module_Path)));
      H.Close;
   exception
      when E : others =>
         Error (Label, Ada.Exceptions.Exception_Message (E));
   end Test_Module_Fails;

   ---------------
   -- Test_Main --
   ---------------

   procedure Test_Main
     (Label       : String;
      Module_Path : String)
   is
      H      : Leander.Handle :=
                 Leander.Create (256 * 1024);
   begin
      H.Load_Module (Module_Path);
      declare
         Result : constant String :=
                    Run_Action (H, "main");
      begin
         if Result /= "I" then
            Fail (Label, "I", Result);
         else
            Test (Label, Pass => True);
         end if;
      end;
      H.Close;
   exception
      when E : others =>
         Error (Label,
                Ada.Exceptions.Exception_Message (E));
   end Test_Main;

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      Handle : Leander.Handle := Leander.Create (256 * 1024);
   begin

      --  Phase 1: Expression-level tests
      --  Type class method dispatch (Eq)

      Test_Eval ("1 == 1", "Bool", "K",
                 Handle);
      Test_Eval ("1 == 2", "Bool", "K I",
                 Handle);
      Test_Eval ("True == True", "Bool", "K",
                 Handle);
      Test_Eval ("True == False", "Bool", "K I",
                 Handle);

      --  Let expressions

      Test_Eval ("let x = 3 in x + 1", "Int", "4",
                 Handle);

      --  The Prelude qualifies its own names, so an expression evaluated
      --  in it may too (#221).
      Test_Eval ("Prelude.foldr (+) 0 [1, 2, 3]", "Int", "6",
                 Handle);

      --  Case expressions on Int

      Test_Eval
        ("case 3 of { 1 -> 10; 2 -> 20; _ -> 30 }",
         "Int", "30",
         Handle);
      Test_Eval
        ("case 2 of { 1 -> 10; 2 -> 20; _ -> 30 }",
         "Int", "20",
         Handle);

      --  A catch-all alternative fills every constructor slot that no
      --  alternative names, and the Scott encoding applies each branch to
      --  that constructor's fields.  The filler must therefore bind exactly
      --  as many as the slot's constructor takes: none for a nullary slot,
      --  and for a named catch-all over a slot with fields, the whole
      --  scrutinee rebuilt from them.

      Test_Eval
        ("case True of { False -> 1; _ -> 2 }",
         "Int", "2",
         Handle);
      Test_Eval
        ("case [] of { (x:xs) -> 1; y -> 2 }",
         "Int", "2",
         Handle);
      Test_Eval
        ("(case [] of { (x:xs) -> 1; y -> 2 }) + 40",
         "Int", "42",
         Handle);
      Test_Eval
        ("case [1,2] of { [] -> 0; ys -> length ys }",
         "Int", "2",
         Handle);
      Test_Eval
        ("case (Just 3) of { Nothing -> 1; y -> 2 }",
         "Int", "2",
         Handle);

      --  If-then-else

      Test_Eval ("if True then 5 else 10",
                 "Int", "5",
                 Handle);
      Test_Eval ("if False then 5 else 10",
                 "Int", "10",
                 Handle);

      --  Higher-order with operator sections

      Test_Eval ("foldr (+) 0 [1,2,3]",
                 "Int", "6",
                 Handle);

      --  List operations

      Test_Eval
        ("sum (concat [[1,2],[3,4]])",
         "Int", "10",
         Handle);
      Test_Eval
        ("sum ([1,2] ++ [3,4])",
         "Int", "10",
         Handle);

      --  Equality with tuple projections

      Test_Eval ("fst (3,4) == 3", "Bool", "K",
                 Handle);
      Test_Eval ("snd (3,4) == 4", "Bool", "K",
                 Handle);

      --  uncurry

      Test_Eval ("uncurry (+) (3,4)",
                 "Int", "7",
                 Handle);

      --  A do-block pattern bind whose continuation is left polymorphic.
      --  The desugaring binds the pattern in a synthetic binding group;
      --  generalising that group used to freshen the continuation's type
      --  variables away from the bind site, stranding its Monad predicate
      --  as an unresolvable <Monad $t> (issue #70).

      Test_Eval
        ("(do { Just x <- Just (Just 1); return x }) == Just 1",
         "Bool", "K",
         Handle);

      --  The same change must not stop an ordinary source-level 'let' from
      --  generalising: i is used here at both Bool and Int.

      Test_Eval ("let i x = x in if i True then i 1 else 2",
                 "Int", "1",
                 Handle);

      --  A local binding whose body raises a class constraint.  Its scheme
      --  has to carry the predicate so the use site can hand it a
      --  dictionary, and the binding has to be elaborated with a matching
      --  dictionary parameter; without both, the constraint was stranded on
      --  a type variable nothing resolved and the expression quietly
      --  evaluated to garbage.

      Test_Eval ("let eq2 x y = x == y in eq2 1 1",
                 "Bool", "K",
                 Handle);
      Test_Eval ("let eq2 x y = x == y in eq2 1 2",
                 "Bool", "K I",
                 Handle);

      --  A let binding sees only the bindings nested outside it, so they
      --  must nest in dependency order however they are written; and
      --  bindings that refer to each other must be compiled together
      --  (issue #63).

      Test_Eval ("let { a = 1; b = a + 1 } in b",
                 "Int", "2",
                 Handle);
      Test_Eval ("let { b = a + 1; a = 1 } in b",
                 "Int", "2",
                 Handle);
      Test_Eval
        ("let { ev 0 = True; ev n = od (n - 1); "
         & "od 0 = False; od n = ev (n - 1) } in ev 10",
         "Bool", "K",
         Handle);

      --  The same, for a class with no defaulting to fall back on: the
      --  monad is fixed only by the use site.

      Test_Eval ("let ret x = return x in ret 1 == Just 1",
                 "Bool", "K",
                 Handle);

      --  seq forcing a value whose Scott encoding is a bare, wholly
      --  unapplied combinator (unit is exactly I).  Regression: the
      --  machine used to strand that head instead of pushing it, so the
      --  pending #primSeq call read past its own arguments.

      Test_Eval ("seq () (1 + 2)",
                 "Int", "3",
                 Handle);

      --  A lambda takes any number of atomic patterns (issue #110).  Ones
      --  that are all variables nest; anything else becomes a
      --  one-equation function.  The last case checks that the result
      --  still generalises through an enclosing let.

      Test_Eval ("(\x y -> y) 1 2",
                 "Int", "2",
                 Handle);
      Test_Eval ("(\x y z -> x * y + z) 2 3 4",
                 "Int", "10",
                 Handle);
      Test_Eval ("(\_ y -> y) 1 2",
                 "Int", "2",
                 Handle);
      Test_Eval ("(\(a,b) -> b) (1,2)",
                 "Int", "2",
                 Handle);
      Test_Eval ("(\(a,b,c) d -> a + b + c + d) (1,2,3) 4",
                 "Int", "10",
                 Handle);
      Test_Eval ("(\(Just x) -> x) (Just 5)",
                 "Int", "5",
                 Handle);
      Test_Eval ("(\0 -> 1) 0",
                 "Int", "1",
                 Handle);
      Test_Eval ("(\x (a,b) _ -> x + a * b) 1 (2,3) True",
                 "Int", "7",
                 Handle);
      Test_Eval ("sum (map (\(a,b) -> a * b) (zip [1,2,3] [4,5,6]))",
                 "Int", "32",
                 Handle);
      Test_Eval ("(\(a,b) -> a == b) (1,1)",
                 "Bool", "K",
                 Handle);
      Test_Eval ("let f = \(a,b) -> a in f (1,True) + fst (f ((2,'c'),3))",
                 "Int", "3",
                 Handle);

      --  (:) is infixr 5, built in; (!!), (++), elem and notElem have the
      --  Report's fixities (issue #121).

      Test_Eval ("length (1 : 2 : [])",
                 "Int", "2",
                 Handle);
      Test_Eval ("length (1 : [[2,3]] !! 0)",
                 "Int", "3",
                 Handle);
      Test_Eval ("2 + [10,20] !! 0",
                 "Int", "12",
                 Handle);
      Test_Eval ("[1] ++ [2] ++ [3] == [1,2,3]",
                 "Bool", "K",
                 Handle);
      Test_Eval ("1 : [2] == [1,2]",
                 "Bool", "K",
                 Handle);
      Test_Eval ("3 `elem` [1,2,3] && True",
                 "Bool", "K",
                 Handle);
      Test_Eval ("length ([(+ 1)] <*> [1,2] ++ [3])",
                 "Int", "3",
                 Handle);

      --  A fixity table entry is a declaration, which a module image
      --  records.  (:) has no declaration, and an operator without one
      --  does not gain one by being used.
      declare
         Declared : Boolean := False;
      begin
         for F of Leander.Parser.All_Fixities loop
            if Ada.Strings.Unbounded.To_String (F.Operator) = ":" then
               Declared := True;
            end if;
         end loop;
         Test ("(:) is not a declared fixity", not Declared);
      end;

      --  An expression that fails to compile is reported and not run, and
      --  leaves the handle usable (issue #117).

      --  A run-time error stops the program with its message, and a value
      --  no alternative matches is one such error (issue #116).

      Test_Runtime_Error
        ("runtime error: error reports its message",
         "error ""boom""",
         "boom");
      Test_Runtime_Error
        ("runtime error: error reports a computed message",
         "error (""a"" ++ show 12)",
         "a12");
      --  An action's effects happen when it runs, so what a program
      --  wrote before failing is not lost (issue #151).
      Test_Output
        ("output: what was written before a runtime error",
         Test_Root & "test_43_io_order.hs",
         "before" & ASCII.LF);
      Test_Output
        ("output: in order around a caught IOError",
         Test_Root & "test_43_io_catch_order.hs",
         "abcd" & ASCII.LF);
      --  Under a qualified-only Prelude import, what the compiler
      --  generates (do, comprehensions, sequences, if, guards,
      --  deriving, the driver's runIO) still means the Prelude's names
      --  (issue #222).
      Test_Output
        ("output: generated code under import qualified Prelude",
         Test_Root & "test_60_qualified_prelude.hs",
         "[2,6]" & ASCII.LF
         & "[QpRed,QpGreen,QpBlue]" & ASCII.LF
         & "(Just 3,Nothing)" & ASCII.LF
         & "[0,1,2]" & ASCII.LF
         & "(True,True)" & ASCII.LF
         & "(QpBox 2 QpBlue,[QpRed,QpGreen,QpBlue])" & ASCII.LF
         & "(QpGreen,True,False)" & ASCII.LF
         & "(3,""abab"")" & ASCII.LF);

      --  Partly applied constructors in instance heads, (,) and (->)
      --  among them, and the Prelude's instances written that way (issue
      --  #84).  Its own handle, through Test_Output, so that the module's
      --  own instance is not seen by later modules.
      Test_Output
        ("output: partly applied constructors in instance heads",
         Test_Root & "test_47_partial_heads.hs",
         "(Right 3,Left 'x')" & ASCII.LF
         & "(('x',4),('a',True,-5))" & ASCII.LF
         & "(19,19)" & ASCII.LF
         & "(2,(1,'a'))" & ASCII.LF
         & "(Right 30,Left ""divide by zero"",Left ""no"")" & ASCII.LF);

      --  Input and files (issue #89).  interact reads as its function
      --  needs: in the trace, each character read (<c>) is followed by
      --  the one it makes, rather than all the reads coming first.
      Test_Output
        ("output: interact reads its input lazily",
         Test_Root & "test_50_interact.hs",
         "<a>b<b>c<" & ASCII.LF & ">" & ASCII.LF & "<>",
         Input => "ab" & ASCII.LF,
         Trace => True);
      Test_Output
        ("output: getLine, readLn, and getChar at the end of input",
         Test_Root & "test_50_input.hs",
         "olleh" & ASCII.LF & "12" & ASCII.LF
         & "Prelude.getChar: end of file" & ASCII.LF
         & "'!'" & ASCII.LF,
         Input => "hello" & ASCII.LF & "7" & ASCII.LF);
      Test_Output
        ("output: writeFile, appendFile and readFile",
         Test_Root & "test_50_files.hs",
         "one" & ASCII.LF & "two" & ASCII.LF & "2" & ASCII.LF
         & "no/such/leander_file.txt: does not exist" & ASCII.LF);
      if Ada.Directories.Exists ("leander_test_50_files.txt") then
         Ada.Directories.Delete_File ("leander_test_50_files.txt");
      end if;

      --  Records (issue #33)
      Test_Output
        ("output: records are built, selected, updated, matched and shown",
         Test_Root & "test_51_records.hs",
         "(3,0)" & ASCII.LF
         & "20" & ASCII.LF
         & "12" & ASCII.LF
         & "(False,True)" & ASCII.LF
         & "9" & ASCII.LF
         & "5" & ASCII.LF
         & "('x',3)" & ASCII.LF
         & "10" & ASCII.LF
         & "4" & ASCII.LF
         & "True" & ASCII.LF
         & "Point {px = 3, py = 0}" & ASCII.LF
         & "Just (Rect {corner = Point {px = 3, py = 0}, "
         & "width = 1, height = 2})" & ASCII.LF
         & "Wrapped {unwrap = 5}" & ASCII.LF
         & "True" & ASCII.LF
         & "True" & ASCII.LF
         & "True" & ASCII.LF);
      Test_Runtime_Error
        ("records: a selector of the wrong constructor fails",
         "radius51 (Rect51 1 2)",
         "No match in record selector radius51",
         Test_Root & "test_51_record_runtime.hs");
      Test_Runtime_Error
        ("records: an update of the wrong constructor fails",
         "radius51 ((Rect51 1 2) { radius51 = 3 })",
         "No match in record update of radius51",
         Test_Root & "test_51_record_runtime.hs");
      Test_Runtime_Error
        ("records: a field left out fails when used",
         "radius51 (Circle51 { })",
         "Missing field in record construction radius51",
         Test_Root & "test_51_record_runtime.hs");
      Test_Runtime_Error
        ("records: one field left out of several fails when used",
         "width51 (Rect51 { height51 = 1 })",
         "Missing field in record construction width51",
         Test_Root & "test_51_record_runtime.hs");
      Test_Module_Reports
        ("records: a field declared twice is reported",
         Test_Root & "test_51_field_declared_twice.hs");
      Test_Module_Reports
        ("records: a shared field at different types is reported",
         Test_Root & "test_51_field_types_differ.hs");
      Test_Module_Reports
        ("records: constructing with a missing field is reported",
         Test_Root & "test_51_no_such_field.hs");
      Test_Module_Reports
        ("records: constructing with a field twice is reported",
         Test_Root & "test_51_field_given_twice.hs");
      Test_Module_Reports
        ("records: updating fields of two types is reported",
         Test_Root & "test_51_update_two_types.hs");
      Test_Module_Reports
        ("records: an update no constructor fits is reported",
         Test_Root & "test_51_update_no_constructor.hs");
      Test_Module_Reports
        ("records: a label that is also a binding is reported",
         Test_Root & "test_51_selector_clash.hs");
      Test_Module_Reports
        ("records: a pattern with a missing field is reported",
         Test_Root & "test_51_pattern_field.hs");
      Test_Module_Reports
        ("records: updating a non-field is reported",
         Test_Root & "test_51_update_not_field.hs");
      Test_Module_Reports
        ("records: a label two types declare is reported",
         Test_Root & "test_51_label_two_types.hs");

      Test_Runtime_Error
        ("runtime error: an IOError nothing catches",
         "ioError (userError ""uncaught"")",
         "user error (uncaught)",
         Action => True);
      Test_Runtime_Error
        ("runtime error: a do bind that does not match in IO",
         "do { [x] <- return [1, 2]; return x }",
         "Pattern match failure in do expression",
         Action => True);
      Test_Runtime_Error
        ("runtime error: read with no parse",
         "(read ""[1,"" ++ [0]) == [0]",
         "Prelude.read: no parse");
      Test_Runtime_Error
        ("runtime error: a Prelude error",
         "head []",
         "Prelude.head: empty list");
      Test_Runtime_Error
        ("runtime error: undefined",
         "undefined :: Int",
         "Prelude.undefined");
      Test_Runtime_Error
        ("runtime error: quot by zero",
         "(7 :: Int) `quot` 0",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: rem by zero",
         "(7 :: Int) `rem` 0",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: div by zero",
         "(7 :: Int) `div` 0",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: mod by zero",
         "(7 :: Int) `mod` 0",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: quotRem by zero",
         "snd ((7 :: Int) `quotRem` 0)",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: divMod by zero",
         "snd ((7 :: Int) `divMod` 0)",
         "divide by zero");
      Test_Runtime_Error
        ("runtime error: a case that matches nothing",
         "case Nothing of { Just x -> x }",
         "Non-exhaustive patterns");
      Test_Runtime_Error
        ("runtime error: a function that matches nothing",
         "let { g (Just x) = x } in g Nothing",
         "Non-exhaustive patterns in g");
      Test_Runtime_Error
        ("runtime error: a lambda that matches nothing",
         "(\(Just x) -> x) Nothing",
         "Non-exhaustive patterns");
      Test_Runtime_Error
        ("runtime error: a literal that matches nothing",
         "case 3 of { 1 -> 0 }",
         "Non-exhaustive patterns");

      Leander.Clear_Errors;
      --  undefined is an error only when it is needed (#179).
      Test_Eval ("length [undefined, undefined]", "Int", "2", Handle);
      Test_Eval ("fst (1 :: Int, undefined)", "Int", "1", Handle);
      Test_Rejected ("1 + True", Handle);
      --  No instance can match a function type: a type error, not a crash
      --  when the program is linked (issue #76).
      Test_Rejected ("show map", Handle);
      Test_Rejected ("length (show [id])", Handle);
      --  A type variable no default resolves is ambiguous (#158): Ord on
      --  the Left type nothing fixes, and read's result that only show
      --  consumes.
      Test_Rejected ("compare (Right 2) (Right 1)", Handle);
      Test_Rejected ("show (read ""1"")", Handle);
      Test_Rejected ("let { f x = show (read x) } in f ""1""", Handle);
      --  Still defaulted where a numeric class constrains it, and kept
      --  where the binding's type mentions it.
      Test_Eval ("compare (Just 2) (Just 1) == GT", "Bool", "K", Handle);
      Test_Eval ("let { f x = length (show x) } in f 33", "Int", "2",
                 Handle);
      Test_Rejected ("let { g :: a -> a; g x = True } in 1", Handle);
      --  Not a pattern: reported, not raised, and nothing is run (#237).
      Test_Rejected ("let { f (g x) = x } in f 3", Handle);
      Test_Rejected ("let { f (- x) = x } in f 3", Handle);
      Test_Rejected ("case 3 of { (\y -> y) -> 1 }", Handle);
      Test_Rejected ("do { (g x) <- Just 3; return x }", Handle);
      Test_Rejected ("let { f = } in 3", Handle);
      --  An expression signature is checked as a declared binding's is
      --  (#196).
      Test_Rejected ("1 :: Bool", Handle);
      Test_Rejected ("(\x -> x) :: a -> b", Handle);
      Test_Rejected ("(\x -> x + 1) :: a -> a", Handle);
      Leander.Clear_Errors;

      --  Prelude's last returned [x] from one branch and an element from
      --  the other.  Inference used to drop the conflict instead of
      --  reporting it (issue #93).

      Test_Eval ("last [1,2,3]",
                 "Int", "3",
                 Handle);

      --  A dot only joins a qualified name when it is written tight
      --  against a module-shaped component either side, so composition
      --  keeps working whether or not it is spaced.
      Test_Eval ("(negate . negate) 5",
                 "Int", "5",
                 Handle);
      Test_Eval ("(negate.negate) 5",
                 "Int", "5",
                 Handle);

      --  Phase 2: Module tests (non-IO)
      --  Simple function definition

      Test_Module
        ("module: function",
         Test_Root & "test_01_function.hs",
         "double 21", "42",
         Handle);

      --  Bool pattern matching in module

      Test_Module
        ("module: bool pattern",
         Test_Root & "test_02_bool_pattern.hs",
         "toggle True", "K I",
         Handle);

      --  Local data type definition

      Test_Module
        ("module: data type",
         Test_Root & "test_03_data_type.hs",
         "colorNum Green", "2",
         Handle);

      --  Type class usage in module

      --  newtype: a value of a newtype IS the value of its field, with no
      --  wrapper of any kind, so `Age 65` must evaluate to the bare integer
      --  65 rather than to a Scott-encoded closure over it (issue #52).

      Test_Module
        ("module: newtype value has no wrapper",
         Test_Root & "test_18_newtype.hs",
         "bare", "65",
         Handle);
      Test_Module
        ("module: newtype field pattern binds the value itself",
         Test_Root & "test_18_newtype.hs",
         "unwrapped", "65",
         Handle);
      Test_Module
        ("module: newtype rewrapped in a case alternative",
         Test_Root & "test_18_newtype.hs",
         "bumped", "66",
         Handle);
      Test_Module
        ("module: parametric newtype nested over another newtype",
         Test_Root & "test_18_newtype.hs",
         "nested", "7",
         Handle);
      Test_Module
        ("module: newtype patterns in several argument positions",
         Test_Root & "test_18_newtype.hs",
         "compared", "K",
         Handle);
      Test_Module
        ("module: newtype over a structured field",
         Test_Root & "test_18_newtype.hs",
         "inTuple", "3",
         Handle);
      Test_Module
        ("module: deriving Eq on a newtype",
         Test_Root & "test_18_newtype.hs",
         "derivedEq", "K",
         Handle);
      Test_Module
        ("module: deriving Eq on a newtype, unequal",
         Test_Root & "test_18_newtype.hs",
         "derivedNe", "K I",
         Handle);
      Test_Module
        ("module: a class instance for a newtype",
         Test_Root & "test_18_newtype.hs",
         "viaClass", "9",
         Handle);
      Test_Module
        ("module: newtype over a function field",
         Test_Root & "test_18_newtype.hs",
         "funcField", "42",
         Handle);

      --  Type synonyms (issue #51).  A synonym is a compile-time rewrite
      --  with no runtime trace, so every one of these must behave exactly
      --  as the type it stands for.

      Test_Module
        ("module: synonym is transparent to the type it names",
         Test_Root & "test_19_type_synonym.hs",
         "viaSynonym", "42",
         Handle);
      Test_Module
        ("module: synonym with a parameter",
         Test_Root & "test_19_type_synonym.hs",
         "dupped", "14",
         Handle);

      --  Guards

      Test_Module
        ("module: a guard set ending in otherwise takes the first true arm",
         Test_Root & "test_20_guards.hs",
         "gdPosOne", "1",
         Handle);
      Test_Module
        ("module: a middle guard arm",
         Test_Root & "test_20_guards.hs",
         "gdNegOne", "-1",
         Handle);
      Test_Module
        ("module: the otherwise arm",
         Test_Root & "test_20_guards.hs",
         "gdZero", "0",
         Handle);
      Test_Module
        ("module: every guard failing continues at the next equation",
         Test_Root & "test_20_guards.hs",
         "gdZeroed", "2",
         Handle);
      Test_Module
        ("module: a guard succeeding stops before the next equation",
         Test_Root & "test_20_guards.hs",
         "gdBig", "1",
         Handle);
      Test_Module
        ("module: falling through two equations to the catch-all",
         Test_Root & "test_20_guards.hs",
         "gdSmall", "3",
         Handle);
      Test_Module
        ("module: a guard on a constructor pattern succeeds",
         Test_Root & "test_20_guards.hs",
         "gdSomeBig", "9",
         Handle);
      Test_Module
        ("module: a guard on a constructor pattern falls through",
         Test_Root & "test_20_guards.hs",
         "gdSomeSmall", "0",
         Handle);
      Test_Module
        ("module: a constructor that matches no alternative still falls through",
         Test_Root & "test_20_guards.hs",
         "gdNoneAtAll", "0",
         Handle);
      Test_Module
        ("module: comma-separated guards conjoin",
         Test_Root & "test_20_guards.hs",
         "gdInRange", "1",
         Handle);
      Test_Module
        ("module: a leading comma guard failing falls through",
         Test_Root & "test_20_guards.hs",
         "gdTooSmall", "0",
         Handle);
      Test_Module
        ("module: a trailing comma guard failing falls through",
         Test_Root & "test_20_guards.hs",
         "gdTooBig", "0",
         Handle);
      Test_Module
        ("module: a staged guarded function can still recurse",
         Test_Root & "test_20_guards.hs",
         "gdCounted", "42",
         Handle);
      Test_Module
        ("module: a guard on a multi-argument function",
         Test_Root & "test_20_guards.hs",
         "gdFirstBigger", "1",
         Handle);
      Test_Module
        ("module: a multi-argument guard falling to a literal equation",
         Test_Root & "test_20_guards.hs",
         "gdFirstZero", "2",
         Handle);
      Test_Module
        ("module: a multi-argument guard falling to the catch-all",
         Test_Root & "test_20_guards.hs",
         "gdNeither", "3",
         Handle);
      Test_Module
        ("module: a guard on a case alternative",
         Test_Root & "test_20_guards.hs",
         "gdOver10", "1",
         Handle);
      Test_Module
        ("module: a second guard arm on a case alternative",
         Test_Root & "test_20_guards.hs",
         "gdOver5", "2",
         Handle);
      Test_Module
        ("module: a case alternative falling through its guards",
         Test_Root & "test_20_guards.hs",
         "gdIsZero", "3",
         Handle);
      Test_Module
        ("module: a case alternative falling through to the catch-all",
         Test_Root & "test_20_guards.hs",
         "gdOther", "4",
         Handle);
      Test_Module
        ("module: a class-constrained guard keeps its dictionary",
         Test_Root & "test_20_guards.hs",
         "gdOrdBigger", "1",
         Handle);
      Test_Module
        ("module: a class-constrained guard falls through",
         Test_Root & "test_20_guards.hs",
         "gdOrdSmaller", "0",
         Handle);
      Test_Module
        ("module: the same guarded function at another instance",
         Test_Root & "test_20_guards.hs",
         "gdOrdChar", "1",
         Handle);
      Test_Module
        ("module: a guard returning either parameter (first)",
         Test_Root & "test_20_guards.hs",
         "gdMaxFirst", "7",
         Handle);
      Test_Module
        ("module: a guard returning either parameter (second)",
         Test_Root & "test_20_guards.hs",
         "gdMaxSecond", "7",
         Handle);
      Test_Module
        ("module: a guard falling out to rebound parameters (guard)",
         Test_Root & "test_20_guards.hs",
         "gdPickGuard", "1",
         Handle);
      Test_Module
        ("module: a guard falling out to rebound parameters (fall)",
         Test_Root & "test_20_guards.hs",
         "gdPickFall", "5",
         Handle);
      Test_Module
        ("module: a constrained guard returning a parameter (Int)",
         Test_Root & "test_20_guards.hs",
         "gdMaxOrdInt", "9",
         Handle);
      Test_Module
        ("module: a constrained guard returning a parameter (Char)",
         Test_Root & "test_20_guards.hs",
         "gdMaxOrdChar", "122",
         Handle);
      Test_Module
        ("module: a guard reads a where binding",
         Test_Root & "test_20_guards.hs",
         "gdSteppedBig", "18",
         Handle);
      Test_Module
        ("module: a where binding is shared with the otherwise arm",
         Test_Root & "test_20_guards.hs",
         "gdSteppedSmall", "0",
         Handle);

      Test_Module
        ("module: a self-referential where binding is tied with Y",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbOnes", "3",
         Handle);
      Test_Module
        ("module: a constraint used only in a case alternative",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbAlt", "1",
         Handle);
      Test_Module
        ("module: a recursive constrained binding finds a match",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbFound", "1",
         Handle);
      Test_Module
        ("module: a recursive constrained binding finds no match",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbMissing", "0",
         Handle);
      Test_Module
        ("module: a local recursive constrained binding finds a match",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbLocalFound", "1",
         Handle);
      Test_Module
        ("module: a local recursive constrained binding finds no match",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbLocalMissing", "0",
         Handle);
      Test_Module
        ("module: a local constrained binding takes its dictionary",
         Test_Root & "test_21_recursive_bindings.hs",
         "rbLocalSame", "1",
         Handle);

      --  Dependency order and mutual recursion in let and where (issue #63)

      Test_Module
        ("module: a local binding sees a sibling written after it",
         Test_Root & "test_24_let_dependencies.hs",
         "ldChain", "11",
         Handle);
      Test_Module
        ("module: mutually recursive local lists",
         Test_Root & "test_24_let_dependencies.hs",
         "ldCycle", "7",
         Handle);
      Test_Module
        ("module: mutually recursive local functions (even)",
         Test_Root & "test_24_let_dependencies.hs",
         "ldEven", "K",
         Handle);
      Test_Module
        ("module: mutually recursive local functions (odd)",
         Test_Root & "test_24_let_dependencies.hs",
         "ldOdd", "K I",
         Handle);
      Test_Module
        ("module: a constraint shared by a local group (even)",
         Test_Root & "test_24_let_dependencies.hs",
         "ldEvenMatch", "K",
         Handle);
      Test_Module
        ("module: a constraint shared by a local group (odd)",
         Test_Root & "test_24_let_dependencies.hs",
         "ldOddMatch", "K I",
         Handle);
      Test_Module
        ("module: a polymorphic local group used at two types",
         Test_Root & "test_24_let_dependencies.hs",
         "ldLocalAlt", "K",
         Handle);
      Test_Module
        ("module: a top-level binding is generalised before its users",
         Test_Root & "test_24_let_dependencies.hs",
         "ldPolyUse", "K",
         Handle);

      --  Mutually recursive top-level bindings (issue #102)

      Test_Module
        ("module: top-level mutual recursion (even)",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "tmEven 10", "K",
         Handle);
      Test_Module
        ("module: top-level mutual recursion (odd)",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "tmOdd 10", "K I",
         Handle);
      Test_Module
        ("module: top-level mutual recursion through a signature",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "tmOddSig 7", "K",
         Handle);
      Test_Module
        ("module: a constraint shared by a top-level group",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "tmAlt 1 [1,2] && not (tmAlt 1 [2,2])", "K",
         Handle);
      Test_Module
        ("module: a top-level group used at two types",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "not (tmAlt True [True]) && tmAltRest (1 + 2) [4]", "K",
         Handle);
      Test_Module
        ("module: a top-level group through a constrained signature",
         Test_Root & "test_25_toplevel_mutual_recursion.hs",
         "tmAltSig 3 [3,0,3,9] && not (tmAltSigRest 3 [3,0,3,9])", "K",
         Handle);

      --  Escapes in string and character literals (issue #96)

      Test_Module
        ("module: single-character escapes",
         Test_Root & "test_22_escapes.hs",
         "esSimple", "K",
         Handle);
      Test_Module
        ("module: decimal, hex and octal escapes",
         Test_Root & "test_22_escapes.hs",
         "esNumeric", "K",
         Handle);
      Test_Module
        ("module: ASCII control names take the longest match",
         Test_Root & "test_22_escapes.hs",
         "esNames", "K",
         Handle);
      Test_Module
        ("module: the empty escape",
         Test_Root & "test_22_escapes.hs",
         "esEmpty", "K",
         Handle);
      Test_Module
        ("module: caret escapes",
         Test_Root & "test_22_escapes.hs",
         "esCaret", "K",
         Handle);
      Test_Module
        ("module: control-backslash before the closing quote",
         Test_Root & "test_22_escapes.hs",
         "esCaretBackslash", "K",
         Handle);
      Test_Module
        ("module: a string gap on one line",
         Test_Root & "test_22_escapes.hs",
         "esGap", "K",
         Handle);
      Test_Module
        ("module: a string gap across lines",
         Test_Root & "test_22_escapes.hs",
         "esLongGap", "K",
         Handle);
      Test_Module
        ("module: escapes in character literals",
         Test_Root & "test_22_escapes.hs",
         "esChar", "K",
         Handle);
      Test_Module
        ("module: quote characters as literals",
         Test_Root & "test_22_escapes.hs",
         "esQuotes", "73",
         Handle);

      Test_Module
        ("module: synonym with two parameters",
         Test_Root & "test_19_type_synonym.hs",
         "keyed", "3",
         Handle);
      Test_Module
        ("module: synonym defined in terms of another synonym",
         Test_Root & "test_19_type_synonym.hs",
         "swapped", "2",
         Handle);
      Test_Module
        ("module: a synonym the Prelude declared (String)",
         Test_Root & "test_19_type_synonym.hs",
         "shouted", "3",
         Handle);
      Test_Module
        ("module: synonyms in data fields",
         Test_Root & "test_19_type_synonym.hs",
         "aged", "44",
         Handle);
      Test_Module
        ("module: synonym in a newtype field, class and instance head",
         Test_Root & "test_19_type_synonym.hs",
         "sized", "2",
         Handle);

      Test_Module
        ("module: type class",
         Test_Root & "test_04_type_class.hs",
         "same 3 3", "K",
         Handle);

      --  Derived Eq instances

      Test_Module
        ("module: deriving Eq nullary match",
         Test_Root & "test_16_deriving_eq.hs",
         "colorEq", "K",
         Handle);
      Test_Module
        ("module: deriving Eq nullary mismatch",
         Test_Root & "test_16_deriving_eq.hs",
         "colorNe", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq nullary /=",
         Test_Root & "test_16_deriving_eq.hs",
         "colorBl", "K",
         Handle);
      Test_Module
        ("module: deriving Eq args match",
         Test_Root & "test_16_deriving_eq.hs",
         "pairEq", "K",
         Handle);
      Test_Module
        ("module: deriving Eq args mismatch last",
         Test_Root & "test_16_deriving_eq.hs",
         "pairNe1", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq args mismatch first",
         Test_Root & "test_16_deriving_eq.hs",
         "pairNe2", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq mixed nullary",
         Test_Root & "test_16_deriving_eq.hs",
         "mixLL", "K",
         Handle);
      Test_Module
        ("module: deriving Eq mixed arity",
         Test_Root & "test_16_deriving_eq.hs",
         "mixRR", "K",
         Handle);
      Test_Module
        ("module: deriving Eq cross constructor",
         Test_Root & "test_16_deriving_eq.hs",
         "mixLR", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq same constructor diff args",
         Test_Root & "test_16_deriving_eq.hs",
         "mixRdif", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq recursive match",
         Test_Root & "test_16_deriving_eq.hs",
         "recEq", "K",
         Handle);
      Test_Module
        ("module: deriving Eq recursive mismatch",
         Test_Root & "test_16_deriving_eq.hs",
         "recNe", "K I",
         Handle);
      Test_Module
        ("module: deriving Eq recursive minimal",
         Test_Root & "test_16_deriving_eq.hs",
         "recNil", "K",
         Handle);

      --  A downstream module's own instance of a Prelude class (Eq),
      --  providing only "==" and relying on the class's default "/="
      --  (issue #65 follow-up: default methods compile once, generically,
      --  per class -- rather than being spliced into each instance's own
      --  AST -- so this works whether Prelude itself came from source or
      --  from a .skix image; see leander-tests-images.adb for the .skix
      --  case).

      Test_Module
        ("module: instance omits a defaulted method",
         Test_Root & "test_17_default_method.hs",
         "Foo 1 /= Foo 2", "K",
         Handle);
      Test_Module
        ("module: a default using its own method at another type",
         Test_Root & "test_23_default_uses_own_method.hs",
         "dmDoubled", "20",
         Handle);
      Test_Module
        ("module: Enum's default enumFromTo on a user type",
         Test_Root & "test_23_default_uses_own_method.hs",
         "dmColors == [0,1,2]", "K",
         Handle);
      Test_Module
        ("module: a Char range",
         Test_Root & "test_23_default_uses_own_method.hs",
         "dmLetters == ""abcde""", "K",
         Handle);

      --  Show as the Haskell 2010 Report has it (issue #79)

      Test_Module
        ("module: show: shInt",
         Test_Root & "test_29_show.hs",
         "shInt", "K",
         Handle);
      Test_Module
        ("module: show: shNegative",
         Test_Root & "test_29_show.hs",
         "shNegative", "K",
         Handle);
      Test_Module
        ("module: show: shNegativeArg",
         Test_Root & "test_29_show.hs",
         "shNegativeArg", "K",
         Handle);
      Test_Module
        ("module: show: shNested",
         Test_Root & "test_29_show.hs",
         "shNested", "K",
         Handle);
      Test_Module
        ("module: show: shList",
         Test_Root & "test_29_show.hs",
         "shList", "K",
         Handle);
      Test_Module
        ("module: show: shEmptyList",
         Test_Root & "test_29_show.hs",
         "shEmptyList", "K",
         Handle);
      Test_Module
        ("module: show: shChar",
         Test_Root & "test_29_show.hs",
         "shChar", "K",
         Handle);
      Test_Module
        ("module: show: shQuoteChar",
         Test_Root & "test_29_show.hs",
         "shQuoteChar", "K",
         Handle);
      Test_Module
        ("module: show: shNewline",
         Test_Root & "test_29_show.hs",
         "shNewline", "K",
         Handle);
      Test_Module
        ("module: show: shString",
         Test_Root & "test_29_show.hs",
         "shString", "K",
         Handle);
      Test_Module
        ("module: show: shEscapes",
         Test_Root & "test_29_show.hs",
         "shEscapes", "K",
         Handle);
      Test_Module
        ("module: show: shStrings",
         Test_Root & "test_29_show.hs",
         "shStrings", "K",
         Handle);
      Test_Module
        ("module: show: shEither",
         Test_Root & "test_29_show.hs",
         "shEither", "K",
         Handle);
      Test_Module
        ("module: show: shOrdering",
         Test_Root & "test_29_show.hs",
         "shOrdering", "K",
         Handle);
      Test_Module
        ("module: show: shUnit",
         Test_Root & "test_29_show.hs",
         "shUnit", "K",
         Handle);
      Test_Module
        ("module: show: shMaybes",
         Test_Root & "test_29_show.hs",
         "shMaybes", "K",
         Handle);
      Test_Module
        ("module: show: shProtected",
         Test_Root & "test_29_show.hs",
         "shProtected", "K",
         Handle);
      Test_Module
        ("module: show: shPrecedence",
         Test_Root & "test_29_show.hs",
         "shPrecedence", "K",
         Handle);
      Test_Module
        ("module: show: shShows",
         Test_Root & "test_29_show.hs",
         "shShows", "K",
         Handle);
      Test_Module
        ("module: show: shParen",
         Test_Root & "test_29_show.hs",
         "shParen", "K",
         Handle);
      Test_Module
        ("module: show: shUserList",
         Test_Root & "test_29_show.hs",
         "shUserList", "K",
         Handle);
      Test_Module
        ("module: show: shUserMaybe",
         Test_Root & "test_29_show.hs",
         "shUserMaybe", "K",
         Handle);

      --  A failed match names the function and where it is (issue #116)

      Test_Runtime_Error
        ("module: a failed match reports its location",
         "mfFirst []",
         "test_28_match_failure.hs:6:17: Non-exhaustive patterns in mfFirst",
         Test_Root & "test_28_match_failure.hs");

      --  A default that uses no method of its own class (issue #126)

      Test_Module
        ("module: a default that uses no class method",
         Test_Root & "test_30_constant_default.hs",
         "cdDefault", "K",
         Handle);
      Test_Module
        ("module: an instance overriding that default",
         Test_Root & "test_30_constant_default.hs",
         "cdOverridden", "K",
         Handle);
      Test_Module
        ("module: such a default beside a defined method",
         Test_Root & "test_30_constant_default.hs",
         "cdBesideDefined", "K",
         Handle);
      Test_Module
        ("module: a default that needs only a superclass",
         Test_Root & "test_30_constant_default.hs",
         "cdSuperclass", "K",
         Handle);

      --  Applicative is Monad's superclass (issue #125)

      Test_Module
        ("module: a user monad gets return from pure",
         Test_Root & "test_31_monad.hs",
         "mnBoxReturn", "K",
         Handle);
      Test_Module
        ("module: do in a user monad",
         Test_Root & "test_31_monad.hs",
         "mnBoxDo", "K",
         Handle);
      Test_Module
        ("module: the list monad",
         Test_Root & "test_31_monad.hs",
         "mnListBind", "K",
         Handle);
      Test_Module
        ("module: do in the list monad",
         Test_Root & "test_31_monad.hs",
         "mnListDo", "K",
         Handle);
      Test_Module
        ("module: Maybe's return is the default",
         Test_Root & "test_31_monad.hs",
         "mnMaybe", "K",
         Handle);
      Test_Module_Action
        ("module: IO's return is the default",
         Test_Root & "test_31_monad.hs",
         "mnIO", "K",
         Handle);
      Test_Module_Action
        ("module: IO's <*>",
         Test_Root & "test_31_monad.hs",
         "mnIOAp", "K",
         Handle);

      --  Values that refer to each other are linked as a group (#130)

      Test_Module
        ("module: dictionaries that use each other (<*>)",
         Test_Root & "test_32_dictionary_cycle.hs",
         "dcAp", "K",
         Handle);
      Test_Module
        ("module: dictionaries that use each other (return)",
         Test_Root & "test_32_dictionary_cycle.hs",
         "dcReturn", "K",
         Handle);
      Test_Module
        ("module: a ring through dictionaries and a function",
         Test_Root & "test_32_dictionary_cycle.hs",
         "dcRing", "K",
         Handle);

      --  A constraint provides its superclasses (issue #129)

      Test_Module
        ("module: an instance with no where",
         Test_Root & "test_54_no_where.hs",
         "nwBool", "1",
         Handle);
      Test_Module
        ("module: an instance with a where",
         Test_Root & "test_54_no_where.hs",
         "nwChar", "2",
         Handle);
      Test_Module
        ("module: a class with no where",
         Test_Root & "test_54_no_where.hs",
         "nwLabelled", "11",
         Handle);
      Test_Module_Reports
        ("module: an instance head followed by something else",
         Test_Root & "test_54_where_missing.hs");
      Test_Module
        ("module: a strict field",
         Test_Root & "test_55_strict_fields.hs",
         "sfPair", "3",
         Handle);
      Test_Module
        ("module: a strict polymorphic field",
         Test_Root & "test_55_strict_fields.hs",
         "sfOne", "9",
         Handle);
      Test_Module
        ("module: a strict parenthesised field",
         Test_Root & "test_55_strict_fields.hs",
         "sfBox", "5",
         Handle);
      Test_Module
        ("module: a strict record field",
         Test_Root & "test_55_strict_fields.hs",
         "sfFocused", "7",
         Handle);
      Test_Module_Reports
        ("module: a strict newtype field is reported",
         Test_Root & "test_55_strict_newtype.hs");
      Test_Module
        ("module: a list comprehension",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcSquares", "30",
         Handle);
      Test_Module
        ("module: a list comprehension with a guard",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcGuard", "4",
         Handle);
      Test_Module
        ("module: a list comprehension with a let",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcLet", "60",
         Handle);
      Test_Module
        ("module: a list comprehension with a braced let",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcLetBraces", "203",
         Handle);
      Test_Module
        ("module: a list comprehension skips failed matches",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcPattern", "5",
         Handle);
      Test_Module
        ("module: a list comprehension with two generators",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcNested", "6",
         Handle);
      Test_Module
        ("module: a list comprehension with only a guard",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcGuardOnly", "1",
         Handle);
      Test_Module
        ("module: a list comprehension's first element",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcFirst", "13",
         Handle);
      Test_Module
        ("module: a list comprehension's last element",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcLast", "24",
         Handle);
      Test_Module
        ("module: a list comprehension with tuple generators",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcKeys", "30",
         Handle);
      Test_Module
        ("module: a list comprehension inside another",
         Test_Root & "test_56_list_comprehensions.hs",
         "lcInner", "10",
         Handle);
      Test_Module_Reports
        ("module: an unclosed list comprehension is reported",
         Test_Root & "test_56_comprehension_unclosed.hs");
      Test_Module
        ("module: a left section",
         Test_Root & "test_57_left_sections.hs",
         "lsTimes", "12",
         Handle);
      Test_Module
        ("module: a left section of (-)",
         Test_Root & "test_57_left_sections.hs",
         "lsMinus", "7",
         Handle);
      Test_Module
        ("module: a left section of (/=)",
         Test_Root & "test_57_left_sections.hs",
         "lsNotEqual", "2",
         Handle);
      Test_Module
        ("module: a right section with backticks",
         Test_Root & "test_57_left_sections.hs",
         "lsElem", "2",
         Handle);
      Test_Module
        ("module: a left section with backticks",
         Test_Root & "test_57_left_sections.hs",
         "lsBacktick", "2",
         Handle);
      Test_Module
        ("module: a left section of a constructor",
         Test_Root & "test_57_left_sections.hs",
         "lsCons", "3",
         Handle);
      Test_Module
        ("module: a left section's operand binds more tightly",
         Test_Root & "test_57_left_sections.hs",
         "lsOperand", "7",
         Handle);
      Test_Module
        ("module: a left section of a left-associative operator",
         Test_Root & "test_57_left_sections.hs",
         "lsLeftAssoc", "5",
         Handle);
      Test_Module
        ("module: a left section of a parenthesised operand",
         Test_Root & "test_57_left_sections.hs",
         "lsParenthesised", "9",
         Handle);
      Test_Module
        ("module: a left section of an application",
         Test_Root & "test_57_left_sections.hs",
         "lsApplied", "10",
         Handle);
      Test_Module
        ("module: a left section of a section",
         Test_Root & "test_57_left_sections.hs",
         "lsCompose", "11",
         Handle);
      Test_Module_Reports
        ("module: a left section whose operand binds less tightly",
         Test_Root & "test_57_section_precedence.hs");

      --  Prefix negation (#205).
      Test_Module
        ("module: a prefix negation",
         Test_Root & "test_61_negation.hs",
         "negLeading", "7",
         Handle);
      Test_Module
        ("module: a negation binds as infix minus does",
         Test_Root & "test_61_negation.hs",
         "negLoose", "4",
         Handle);
      Test_Module
        ("module: (- e) is a negation, not a section",
         Test_Root & "test_61_negation.hs",
         "negSection", "7",
         Handle);
      Test_Module
        ("module: (-) is still the operator",
         Test_Root & "test_61_negation.hs",
         "negOperator", "7",
         Handle);
      Test_Module
        ("module: a negation of an expression",
         Test_Root & "test_61_negation.hs",
         "negApplied", "-5",
         Handle);
      Test_Module
        ("module: negative list elements",
         Test_Root & "test_61_negation.hs",
         "negList", "2",
         Handle);
      Test_Module
        ("module: a negation after a looser operator",
         Test_Root & "test_61_negation.hs",
         "negCompare", "K",
         Handle);
      Test_Module
        ("module: a negative literal pattern",
         Test_Root & "test_61_negation.hs",
         "negPatterns", "13",
         Handle);
      Test_Module
        ("module: negative literals in case alternatives",
         Test_Root & "test_61_negation.hs",
         "negCases", "200",
         Handle);
      Test_Module_Reports
        ("module: a negation after a tighter operator",
         Test_Root & "test_61_negation_mixed.hs");

      --  The layout algorithm (#191).
      Test_Module
        ("layout: nested where blocks",
         Test_Root & "test_62_layout.hs",
         "layNested", "7",
         Handle);
      Test_Module
        ("layout: a do block with let and if at its column",
         Test_Root & "test_62_layout.hs",
         "layDoValue", "8",
         Handle);
      Test_Module
        ("layout: a let expression in a guard",
         Test_Root & "test_62_layout.hs",
         "layGuards", "1",
         Handle);
      Test_Module
        ("layout: a list with leading commas",
         Test_Root & "test_62_layout.hs",
         "laySum", "6",
         Handle);
      Test_Module
        ("layout: let and in on one line",
         Test_Root & "test_62_layout.hs",
         "layOneLine", "3",
         Handle);
      Test_Module
        ("layout: a do block closed by a parenthesis",
         Test_Root & "test_62_layout.hs",
         "layParen", "5",
         Handle);
      Test_Module
        ("layout: explicit braces in a layout block",
         Test_Root & "test_62_layout.hs",
         "layBraces", "3",
         Handle);
      Test_Module
        ("layout: a case in a do block",
         Test_Root & "test_62_layout.hs",
         "layCaseValue", "20",
         Handle);
      Test_Module
        ("layout: a where closes a case",
         Test_Root & "test_62_layout.hs",
         "layWheres", "10",
         Handle);
      Test_Module
        ("layout: operators on continuation lines",
         Test_Root & "test_62_layout.hs",
         "layOps", "7",
         Handle);
      Test_Module
        ("layout: a case on one line",
         Test_Root & "test_62_layout.hs",
         "layCaseLine", "5",
         Handle);
      Test_Module
        ("layout: an empty class block",
         Test_Root & "test_62_layout.hs",
         "layAfterEmpty", "4",
         Handle);
      Test_Module_Reports
        ("layout: an equation left of its class's block",
         Test_Root & "test_62_layout_offside.hs");
      Test_Module_Reports
        ("module: an invalid pattern is reported",
         Test_Root & "test_63_invalid_pattern.hs");
      Test_Module_Reports
        ("module: an unbound variable in an implicit binding",
         Test_Root & "test_64_unbound_implicit.hs");
      Test_Module
        ("module: an instance context without parentheses",
         Test_Root & "test_65_instance_context.hs",
         "icMaybe", "K",
         Handle);
      Test_Module
        ("module: an instance for a function type",
         Test_Root & "test_65_instance_context.hs",
         "icFunction", "K",
         Handle);
      Test_Module
        ("module: expression signatures",
         Test_Root & "test_66_expression_signatures.hs",
         "esAll", "K",
         Handle);
      Test_Module_Reports
        ("module: an expression signature too general for its body",
         Test_Root & "test_66_expression_signature_general.hs");
      Test_Module
        ("module: Char literal equations",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpVowels", "K",
         Handle);
      Test_Module
        ("module: nested Char literals fall through",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpNested", "K",
         Handle);
      Test_Module
        ("module: String literal equations",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpString", "K",
         Handle);
      Test_Module
        ("module: Char and String literals in case",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpCases", "K",
         Handle);
      Test_Module
        ("module: literal patterns in a tuple",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpTuples", "K",
         Handle);
      Test_Module
        ("module: an EZConfig-style key parser",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpParseKey", "K",
         Handle);
      Test_Module
        ("module: Char literals after a guard",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpGuards", "K",
         Handle);
      Test_Module
        ("module: a Char literal in a lambda",
         Test_Root & "test_67_char_string_patterns.hs",
         "cpLambda", "K",
         Handle);
      Test_Module
        ("module: a where on a case alternative sees its pattern",
         Test_Root & "test_68_case_where.hs",
         "cwPattern", "K",
         Handle);
      Test_Module
        ("module: a where on a case alternative scopes over its guards",
         Test_Root & "test_68_case_where.hs",
         "cwGuards", "K",
         Handle);
      Test_Module
        ("module: each case alternative has its own where",
         Test_Root & "test_68_case_where.hs",
         "cwSeveral", "K",
         Handle);
      Test_Module
        ("module: a where inside explicit braces",
         Test_Root & "test_68_case_where.hs",
         "cwOneLine", "K",
         Handle);
      Test_Module
        ("module: a function's where after its case",
         Test_Root & "test_68_case_where.hs",
         "cwFunction", "K",
         Handle);
      Test_Module
        ("module: an alternative's where and the function's",
         Test_Root & "test_68_case_where.hs",
         "cwBoth", "K",
         Handle);
      Test_Module
        ("module: a constrained method defined in the instance",
         Test_Root & "test_69_constrained_methods.hs",
         "cmInstance", "K",
         Handle);
      Test_Module
        ("module: a constrained method's class default",
         Test_Root & "test_69_constrained_methods.hs",
         "cmDefault", "K",
         Handle);
      Test_Module
        ("module: a constrained method in a constrained instance",
         Test_Root & "test_69_constrained_methods.hs",
         "cmContext", "K",
         Handle);
      Test_Module
        ("module: a constrained method used twice",
         Test_Root & "test_69_constrained_methods.hs",
         "cmTwice", "K",
         Handle);
      Test_Module
        ("module: constrained methods of a constructor class",
         Test_Root & "test_69_constrained_methods.hs",
         "cmHolder", "K",
         Handle);
      Test_Module
        ("module: a default using a superclass of its own context",
         Test_Root & "test_69_constrained_methods.hs",
         "cmDefaultSuper", "K",
         Handle);
      Test_Module
        ("module: a ratio is in lowest terms",
         Test_Root & "test_70_ratio.hs",
         "raLowest", "K",
         Handle);
      Test_Module
        ("module: Rational arithmetic",
         Test_Root & "test_70_ratio.hs",
         "raArithmetic", "K",
         Handle);
      Test_Module
        ("module: Rational comparison",
         Test_Root & "test_70_ratio.hs",
         "raOrd", "K",
         Handle);
      Test_Module
        ("module: floor, ceiling, truncate and round",
         Test_Root & "test_70_ratio.hs",
         "raRounding", "K",
         Handle);

      --  Data.Bits on Int (#214)

      Test_Module
        ("module: Data.Bits: and",
         Test_Root & "test_72_bits.hs",
         "btAnd", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: or",
         Test_Root & "test_72_bits.hs",
         "btOr", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: xor",
         Test_Root & "test_72_bits.hs",
         "btXor", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: complement",
         Test_Root & "test_72_bits.hs",
         "btComplement", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: shiftL, shiftR and shift",
         Test_Root & "test_72_bits.hs",
         "btShift", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: a shift past the word's width",
         Test_Root & "test_72_bits.hs",
         "btShiftFar", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: bit, setBit, clearBit, complementBit, testBit",
         Test_Root & "test_72_bits.hs",
         "btBits", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: the Report's fixities",
         Test_Root & "test_72_bits.hs",
         "btFixity", "K",
         Handle);
      Test_Module
        ("module: Data.Bits: modifier masks",
         Test_Root & "test_72_bits.hs",
         "btMasks", "K",
         Handle);

      --  Int arithmetic wraps at the width's limit (#258)

      Test_Module
        ("module: Int wraps: addition",
         Test_Root & "test_73_int_wrap.hs",
         "iwAdd", "K",
         Handle);
      Test_Module
        ("module: Int wraps: subtraction",
         Test_Root & "test_73_int_wrap.hs",
         "iwSub", "K",
         Handle);
      Test_Module
        ("module: Int wraps: negate minBound",
         Test_Root & "test_73_int_wrap.hs",
         "iwNegate", "K",
         Handle);
      Test_Module
        ("module: Int wraps: multiplication",
         Test_Root & "test_73_int_wrap.hs",
         "iwMul", "K",
         Handle);
      Test_Module
        ("module: Int wraps: minBound divided by -1",
         Test_Root & "test_73_int_wrap.hs",
         "iwDiv", "K",
         Handle);
      Test_Module
        ("module: Int wraps: a wrapped value computes",
         Test_Root & "test_73_int_wrap.hs",
         "iwRoundTrip", "K",
         Handle);

      --  The Double primitives (#85)

      Test_Module
        ("module: Double: arithmetic",
         Test_Root & "test_75_doubles.hs",
         "dbArith", "K",
         Handle);
      Test_Module
        ("module: Double: equality and <=",
         Test_Root & "test_75_doubles.hs",
         "dbCompare", "K",
         Handle);
      Test_Module
        ("module: Double: signed zeros",
         Test_Root & "test_75_doubles.hs",
         "dbZeros", "K",
         Handle);
      Test_Module
        ("module: Double: infinities",
         Test_Root & "test_75_doubles.hs",
         "dbInfinity", "K",
         Handle);
      Test_Module
        ("module: Double: NaN",
         Test_Root & "test_75_doubles.hs",
         "dbNotANumber", "K",
         Handle);
      Test_Module
        ("module: Double: truncating to Int",
         Test_Root & "test_75_doubles.hs",
         "dbTruncate", "K",
         Handle);
      Test_Module
        ("module: Double: show",
         Test_Root & "test_75_doubles.hs",
         "dbShow", "K",
         Handle);
      Test_Module
        ("module: Double: show with an exponent",
         Test_Root & "test_75_doubles.hs",
         "dbShowExponent", "K",
         Handle);
      Test_Module
        ("module: Double: show of infinities and NaN",
         Test_Root & "test_75_doubles.hs",
         "dbShowSpecial", "K",
         Handle);
      Test_Module
        ("module: Double: show in bulk",
         Test_Root & "test_75_doubles.hs",
         "dbShowMany", "K",
         Handle);

      --  Floating, RealFloat and Read for Double (#85)

      Test_Module
        ("module: Double: exp, log and powers",
         Test_Root & "test_77_floating.hs",
         "flExpLog", "K",
         Handle);
      Test_Module
        ("module: Double: trigonometry",
         Test_Root & "test_77_floating.hs",
         "flTrig", "K",
         Handle);
      Test_Module
        ("module: Double: hyperbolic functions",
         Test_Root & "test_77_floating.hs",
         "flHyperbolic", "K",
         Handle);
      Test_Module
        ("module: Double: outside a function's domain",
         Test_Root & "test_77_floating.hs",
         "flEdges", "K",
         Handle);
      Test_Module
        ("module: Double: atan2",
         Test_Root & "test_77_floating.hs",
         "flAtan2", "K",
         Handle);
      Test_Module
        ("module: Double: isNaN and the like",
         Test_Root & "test_77_floating.hs",
         "flClassify", "K",
         Handle);
      Test_Module
        ("module: Double: exponent, significand and scaleFloat",
         Test_Root & "test_77_floating.hs",
         "flParts", "K",
         Handle);
      Test_Module
        ("module: Double: digits and range",
         Test_Root & "test_77_floating.hs",
         "flWord", "K",
         Handle);
      Test_Module
        ("module: Double: Floating and RealFloat's defaults",
         Test_Root & "test_77_floating.hs",
         "flDefaults", "K",
         Handle);
      Test_Module
        ("module: Double: atan2's default",
         Test_Root & "test_77_floating.hs",
         "flAtan2Default", "K",
         Handle);
      Test_Module
        ("module: Double: read",
         Test_Root & "test_77_floating.hs",
         "flRead", "K",
         Handle);
      Test_Module
        ("module: Double: reads",
         Test_Root & "test_77_floating.hs",
         "flReads", "K",
         Handle);
      Test_Module
        ("module: Double: read of show",
         Test_Root & "test_77_floating.hs",
         "flReadShow", "K",
         Handle);
      Test_Module
        ("module: Double: a read within a read",
         Test_Root & "test_77_floating.hs",
         "flReadNested", "K",
         Handle);

      --  Default declarations (#85)

      Test_Module
        ("module: a default declaration: Fractional",
         Test_Root & "test_78_default.hs",
         "dfFractional", "K",
         Handle);
      Test_Module
        ("module: a default declaration: Integral",
         Test_Root & "test_78_default.hs",
         "dfIntegral", "K",
         Handle);
      Test_Module
        ("module: a default declaration: Floating",
         Test_Root & "test_78_default.hs",
         "dfFloating", "K",
         Handle);
      Test_Module
        ("module: a default declaration: in methods",
         Test_Root & "test_78_default.hs",
         "dfMethods", "K",
         Handle);

      --  Double's literals and instances (#85)

      Test_Module
        ("module: Double: literals",
         Test_Root & "test_76_double.hs",
         "doLiterals", "K",
         Handle);
      Test_Module
        ("module: Double: literals out of range",
         Test_Root & "test_76_double.hs",
         "doLiteralRange", "K",
         Handle);
      Test_Module
        ("module: Double: integer literals",
         Test_Root & "test_76_double.hs",
         "doIntegerLiteral", "K",
         Handle);
      Test_Module
        ("module: Double: literal patterns",
         Test_Root & "test_76_double.hs",
         "doPatterns", "K",
         Handle);
      Test_Module
        ("module: Double: nested literal patterns",
         Test_Root & "test_76_double.hs",
         "doNestedPatterns", "K",
         Handle);
      Test_Module
        ("module: Double: Ord",
         Test_Root & "test_76_double.hs",
         "doOrd", "K",
         Handle);
      Test_Module
        ("module: Double: a NaN is unordered",
         Test_Root & "test_76_double.hs",
         "doNaN", "K",
         Handle);
      Test_Module
        ("module: Double: Num",
         Test_Root & "test_76_double.hs",
         "doNum", "K",
         Handle);
      Test_Module
        ("module: Double: Fractional",
         Test_Root & "test_76_double.hs",
         "doFractional", "K",
         Handle);
      Test_Module
        ("module: Double: Show",
         Test_Root & "test_76_double.hs",
         "doShow", "K",
         Handle);
      Test_Module
        ("module: Double: RealFrac",
         Test_Root & "test_76_double.hs",
         "doRealFrac", "K",
         Handle);
      Test_Module
        ("module: Double: the fraction of a large Double",
         Test_Root & "test_76_double.hs",
         "doBigFraction", "K",
         Handle);
      Test_Module
        ("module: Double: toRational",
         Test_Root & "test_76_double.hs",
         "doRational", "K",
         Handle);
      Test_Module
        ("module: Double: toRational there and back",
         Test_Root & "test_76_double.hs",
         "doRationalMany", "K",
         Handle);
      Test_Module
        ("module: Double: Enum",
         Test_Root & "test_76_double.hs",
         "doEnum", "K",
         Handle);
      Test_Module
        ("module: Double: a program",
         Test_Root & "test_76_double.hs",
         "doProgram", "K",
         Handle);
      Test_Output
        ("module: Double: print",
         Test_Root & "test_76_double.hs",
         "3.7" & ASCII.LF & "4.7" & ASCII.LF
         & "[0.25,0.5,0.75]" & ASCII.LF);

      --  MonadFail, and do binds of patterns that can fail (#180)

      Test_Module
        ("module: MonadFail: a list skips a value that does not match",
         Test_Root & "test_74_monad_fail.hs",
         "mfList", "K",
         Handle);
      Test_Module
        ("module: MonadFail: Maybe gives Nothing",
         Test_Root & "test_74_monad_fail.hs",
         "mfMaybe", "K",
         Handle);
      Test_Module
        ("module: MonadFail: fail in lists and Maybe",
         Test_Root & "test_74_monad_fail.hs",
         "mfFail", "K",
         Handle);
      Test_Module
        ("module: MonadFail: a literal pattern",
         Test_Root & "test_74_monad_fail.hs",
         "mfLiteral", "K",
         Handle);
      Test_Module
        ("module: MonadFail: a pattern that cannot fail needs no instance",
         Test_Root & "test_74_monad_fail.hs",
         "mfCannotFail", "K",
         Handle);
      Test_Module_Action
        ("module: MonadFail: IO fails with an IOError",
         Test_Root & "test_74_monad_fail.hs",
         "mfIO", "K",
         Handle);
      Test_Module
        ("module: a ratio shown",
         Test_Root & "test_70_ratio.hs",
         "raShow", "K",
         Handle);
      Test_Module
        ("module: Integral, Real and Fractional functions",
         Test_Root & "test_70_ratio.hs",
         "raFunctions", "K",
         Handle);
      Test_Module
        ("module: a Fractional type defaults to Double",
         Test_Root & "test_70_ratio.hs",
         "raDefault", "K",
         Handle);
      Test_Module
        ("module: approxRational",
         Test_Root & "test_70_ratio.hs",
         "raApprox", "K",
         Handle);
      Test_Module
        ("module: an infix constructor built and matched",
         Test_Root & "test_71_infix_constructors.hs",
         "icConstruct", "K",
         Handle);
      Test_Module
        ("module: an infix constructor used prefix",
         Test_Root & "test_71_infix_constructors.hs",
         "icPrefix", "K",
         Handle);
      Test_Module
        ("module: an infix constructor's fixity",
         Test_Root & "test_71_infix_constructors.hs",
         "icFixity", "K",
         Handle);
      Test_Module
        ("module: a constructor operator declared prefix",
         Test_Root & "test_71_infix_constructors.hs",
         "icDeclaredPrefix", "K",
         Handle);
      Test_Module
        ("module: a constructor name declared infix",
         Test_Root & "test_71_infix_constructors.hs",
         "icDeclaredInfix", "K",
         Handle);
      Test_Module
        ("module: derived Show of infix constructors",
         Test_Root & "test_71_infix_constructors.hs",
         "icShow", "K",
         Handle);
      Test_Module
        ("module: derived Read of infix constructors",
         Test_Root & "test_71_infix_constructors.hs",
         "icRead", "K",
         Handle);
      Test_Module
        ("module: derived Ord of an infix constructor",
         Test_Root & "test_71_infix_constructors.hs",
         "icOrd", "K",
         Handle);
      Test_Module
        ("module: an as-pattern",
         Test_Root & "test_58_as_patterns.hs",
         "asFocused", "2",
         Handle);
      Test_Module
        ("module: an as-pattern that fails falls through",
         Test_Root & "test_58_as_patterns.hs",
         "asUnchanged", "5",
         Handle);
      Test_Module
        ("module: an as-pattern's name is the whole value",
         Test_Root & "test_58_as_patterns.hs",
         "asDupLength", "4",
         Handle);
      Test_Module
        ("module: a nested as-pattern",
         Test_Root & "test_58_as_patterns.hs",
         "asNestedValue", "4",
         Handle);
      Test_Module
        ("module: an as-pattern in a case",
         Test_Root & "test_58_as_patterns.hs",
         "asCase", "5",
         Handle);
      Test_Module
        ("module: an as-pattern in a lambda",
         Test_Root & "test_58_as_patterns.hs",
         "asLambda", "7",
         Handle);
      Test_Module
        ("module: an as-pattern of a variable",
         Test_Root & "test_58_as_patterns.hs",
         "asVariable", "8",
         Handle);
      Test_Module
        ("module: an as-pattern with a guard",
         Test_Root & "test_58_as_patterns.hs",
         "asGuarded", "3",
         Handle);
      Test_Module
        ("module: an as-pattern in a let",
         Test_Root & "test_58_as_patterns.hs",
         "asLet", "8",
         Handle);
      Test_Module
        ("module: an as-pattern binding",
         Test_Root & "test_58_as_patterns.hs",
         "asBound", "13",
         Handle);
      Test_Module
        ("module: an as-pattern in a generator",
         Test_Root & "test_58_as_patterns.hs",
         "asComprehension", "3",
         Handle);
      Test_Module
        ("module: an as-pattern of an as-pattern",
         Test_Root & "test_58_as_patterns.hs",
         "asTwice", "9",
         Handle);
      Test_Module_Reports
        ("module: an as-pattern as an expression is reported",
         Test_Root & "test_58_as_expression.hs");
      Test_Module
        ("module: Data.Maybe: fromMaybe",
         Test_Root & "test_59_standard_modules.hs",
         "stdFromMaybe", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: fromJust",
         Test_Root & "test_59_standard_modules.hs",
         "stdFromJust", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: isJust and isNothing",
         Test_Root & "test_59_standard_modules.hs",
         "stdIsJust", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: catMaybes",
         Test_Root & "test_59_standard_modules.hs",
         "stdCatMaybes", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: mapMaybe",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapMaybe", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: listToMaybe",
         Test_Root & "test_59_standard_modules.hs",
         "stdListToMaybe", "K",
         Handle);
      Test_Module
        ("module: Data.Maybe: maybeToList",
         Test_Root & "test_59_standard_modules.hs",
         "stdMaybeToList", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: when and unless",
         Test_Root & "test_59_standard_modules.hs",
         "stdWhen", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: forM",
         Test_Root & "test_59_standard_modules.hs",
         "stdForM", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: foldM",
         Test_Root & "test_59_standard_modules.hs",
         "stdFoldM", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: foldM stops at a failure",
         Test_Root & "test_59_standard_modules.hs",
         "stdFoldMFails", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: replicateM",
         Test_Root & "test_59_standard_modules.hs",
         "stdReplicateM", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: zipWithM",
         Test_Root & "test_59_standard_modules.hs",
         "stdZipWithM", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: liftM",
         Test_Root & "test_59_standard_modules.hs",
         "stdLiftM", "K",
         Handle);
      Test_Module
        ("module: Control.Monad: liftM2",
         Test_Root & "test_59_standard_modules.hs",
         "stdLiftM2", "K",
         Handle);
      Test_Module
        ("module: Data.List: sort",
         Test_Root & "test_59_standard_modules.hs",
         "stdSort", "K",
         Handle);
      Test_Module
        ("module: Data.List: sortBy is stable",
         Test_Root & "test_59_standard_modules.hs",
         "stdSortBy", "K",
         Handle);
      Test_Module
        ("module: Data.List: insert",
         Test_Root & "test_59_standard_modules.hs",
         "stdInsert", "K",
         Handle);
      Test_Module
        ("module: Data.List: nub",
         Test_Root & "test_59_standard_modules.hs",
         "stdNub", "K",
         Handle);
      Test_Module
        ("module: Data.List: delete",
         Test_Root & "test_59_standard_modules.hs",
         "stdDelete", "K",
         Handle);
      Test_Module
        ("module: Data.List: list difference",
         Test_Root & "test_59_standard_modules.hs",
         "stdDifference", "K",
         Handle);
      Test_Module
        ("module: Data.List: find",
         Test_Root & "test_59_standard_modules.hs",
         "stdFind", "K",
         Handle);
      Test_Module
        ("module: Data.List: partition",
         Test_Root & "test_59_standard_modules.hs",
         "stdPartition", "K",
         Handle);
      Test_Module
        ("module: Data.List: intercalate",
         Test_Root & "test_59_standard_modules.hs",
         "stdIntercalate", "K",
         Handle);
      Test_Module
        ("module: Data.List: isPrefixOf and isSuffixOf",
         Test_Root & "test_59_standard_modules.hs",
         "stdPrefix", "K",
         Handle);
      Test_Module
        ("module: Data.Char: toUpper and toLower",
         Test_Root & "test_59_standard_modules.hs",
         "stdCase", "K",
         Handle);
      Test_Module
        ("module: Data.Char: ord and chr",
         Test_Root & "test_59_standard_modules.hs",
         "stdOrdChr", "K",
         Handle);
      Test_Module
        ("module: Data.Char: character classes",
         Test_Root & "test_59_standard_modules.hs",
         "stdClasses", "K",
         Handle);
      Test_Module
        ("module: Data.Map: construction and conversion",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapBuild", "K",
         Handle);
      Test_Module
        ("module: Data.Map: lookup, member, findWithDefault, (!)",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapLookup", "K",
         Handle);
      Test_Module
        ("module: Data.Map: insert, delete, adjust, alter",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapUpdate", "K",
         Handle);
      Test_Module
        ("module: Data.Map: stays ordered through many updates",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapBalance", "K",
         Handle);
      Test_Module
        ("module: Data.Map: map, filter, folds",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapTraverse", "K",
         Handle);
      Test_Module
        ("module: Data.Map: union and unionWith",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapUnion", "K",
         Handle);
      Test_Module
        ("module: Data.Map: Eq, Show and Functor",
         Test_Root & "test_59_standard_modules.hs",
         "stdMapInstances", "K",
         Handle);
      Test_Module
        ("module: Data.Monoid: lists, (), Ordering",
         Test_Root & "test_59_standard_modules.hs",
         "stdMonoidBasics", "K",
         Handle);
      Test_Module
        ("module: Data.Monoid: Maybe and tuples",
         Test_Root & "test_59_standard_modules.hs",
         "stdMonoidMaybeTuples", "K",
         Handle);
      Test_Module
        ("module: Data.Monoid: functions",
         Test_Root & "test_59_standard_modules.hs",
         "stdMonoidFunctions", "K",
         Handle);
      Test_Module
        ("module: Data.Monoid: Endo, All, Any, Sum, Product, First, Last",
         Test_Root & "test_59_standard_modules.hs",
         "stdMonoidNewtypes", "K",
         Handle);
      --  A module's own >>=, >>, concatMap and enumFromTo leave the
      --  code generated for do, comprehensions and sequences alone
      --  (issue #222).
      Test_Module
        ("module: own names: the module's own operators and functions",
         Test_Root & "test_60_own_bind.hs",
         "obOwn", "K",
         Handle);
      Test_Module
        ("module: own names: do keeps the Prelude's >>= and >>",
         Test_Root & "test_60_own_bind.hs",
         "obDo", "K",
         Handle);
      Test_Module
        ("module: own names: a comprehension keeps the Prelude's concatMap",
         Test_Root & "test_60_own_bind.hs",
         "obComprehension", "K",
         Handle);
      Test_Module
        ("module: own names: a sequence keeps the Prelude's enumFromTo",
         Test_Root & "test_60_own_bind.hs",
         "obRange", "K",
         Handle);
      Test_Module
        ("module: superclass: scSameInt",
         Test_Root & "test_33_superclasses.hs",
         "scSameInt", "K",
         Handle);
      Test_Module
        ("module: superclass: scSameChar",
         Test_Root & "test_33_superclasses.hs",
         "scSameChar", "K",
         Handle);
      Test_Module
        ("module: superclass: scListsEqual",
         Test_Root & "test_33_superclasses.hs",
         "scListsEqual", "K",
         Handle);
      Test_Module
        ("module: superclass: scShown",
         Test_Root & "test_33_superclasses.hs",
         "scShown", "K",
         Handle);
      Test_Module
        ("module: superclass: scMonad",
         Test_Root & "test_33_superclasses.hs",
         "scMonad", "K",
         Handle);
      Test_Module
        ("module: superclass: scDeclared",
         Test_Root & "test_33_superclasses.hs",
         "scDeclared", "K",
         Handle);
      Test_Module
        ("module: superclass: scInstance",
         Test_Root & "test_33_superclasses.hs",
         "scInstance", "K",
         Handle);
      Test_Module
        ("module: superclass: scThroughInstance",
         Test_Root & "test_33_superclasses.hs",
         "scThroughInstance", "K",
         Handle);

      --  Equations are tried in order, and fall through (issue #120)

      Test_Module
        ("module: equation order: eoIndex",
         Test_Root & "test_34_equation_order.hs",
         "eoIndex", "K",
         Handle);
      Test_Module
        ("module: equation order: eoNthLater",
         Test_Root & "test_34_equation_order.hs",
         "eoNthLater", "K",
         Handle);
      Test_Module
        ("module: equation order: eoFallThrough",
         Test_Root & "test_34_equation_order.hs",
         "eoFallThrough", "K",
         Handle);
      Test_Module
        ("module: equation order: eoVariableFirst",
         Test_Root & "test_34_equation_order.hs",
         "eoVariableFirst", "K",
         Handle);
      Test_Module
        ("module: equation order: eoSameConstructor",
         Test_Root & "test_34_equation_order.hs",
         "eoSameConstructor", "K",
         Handle);
      Test_Module
        ("module: equation order: eoDeeper",
         Test_Root & "test_34_equation_order.hs",
         "eoDeeper", "K",
         Handle);

      --  Patterns nest (issue #109)

      Test_Module
        ("module: nested patterns: npJusts",
         Test_Root & "test_36_nested_patterns.hs",
         "npJusts", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npCons",
         Test_Root & "test_36_nested_patterns.hs",
         "npCons", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npTuple",
         Test_Root & "test_36_nested_patterns.hs",
         "npTuple", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npLiteral",
         Test_Root & "test_36_nested_patterns.hs",
         "npLiteral", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npLists",
         Test_Root & "test_36_nested_patterns.hs",
         "npLists", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npInList",
         Test_Root & "test_36_nested_patterns.hs",
         "npInList", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npCase",
         Test_Root & "test_36_nested_patterns.hs",
         "npCase", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npLambda",
         Test_Root & "test_36_nested_patterns.hs",
         "npLambda", "K",
         Handle);
      Test_Module
        ("module: nested patterns: npColumns",
         Test_Root & "test_36_nested_patterns.hs",
         "npColumns", "K",
         Handle);

      --  Integer literals are overloaded, and default to Int (issue #82)

      Test_Module
        ("module: literals: olLiteral",
         Test_Root & "test_37_literals.hs",
         "olLiteral", "K",
         Handle);
      Test_Module
        ("module: literals: olArith",
         Test_Root & "test_37_literals.hs",
         "olArith", "K",
         Handle);
      Test_Module
        ("module: literals: olShown",
         Test_Root & "test_37_literals.hs",
         "olShown", "K",
         Handle);
      Test_Module
        ("module: literals: olPattern",
         Test_Root & "test_37_literals.hs",
         "olPattern", "K",
         Handle);
      Test_Module
        ("module: literals: olGeneric",
         Test_Root & "test_37_literals.hs",
         "olGeneric", "K",
         Handle);
      Test_Module
        ("module: literals: olDefault",
         Test_Root & "test_37_literals.hs",
         "olDefault", "K",
         Handle);
      Test_Module
        ("module: literals: olRange",
         Test_Root & "test_37_literals.hs",
         "olRange", "K",
         Handle);

      --  IO actions fail with an IOError, which catch handles (issue #88)

      Test_Module_Action
        ("module: IO errors: ieCaught",
         Test_Root & "test_38_io_errors.hs",
         "ieCaught", "K",
         Handle);
      Test_Module_Action
        ("module: IO errors: ieFlow",
         Test_Root & "test_38_io_errors.hs",
         "ieFlow", "K",
         Handle);
      Test_Module_Action
        ("module: IO errors: ieNoError",
         Test_Root & "test_38_io_errors.hs",
         "ieNoError", "K",
         Handle);
      Test_Module_Action
        ("module: IO errors: ieNested",
         Test_Root & "test_38_io_errors.hs",
         "ieNested", "K",
         Handle);
      Test_Module_Action
        ("module: IO errors: ieMapM",
         Test_Root & "test_38_io_errors.hs",
         "ieMapM", "K",
         Handle);
      Test_Module
        ("module: IO errors: ieEq",
         Test_Root & "test_38_io_errors.hs",
         "ieEq", "K",
         Handle);
      Test_Module_Action
        ("module: IO errors: ieDo",
         Test_Root & "test_38_io_errors.hs",
         "ieDo", "K",
         Handle);

      --  Names that differ only in case are different names (issue #143)

      Test_Module
        ("module: case-sensitive values",
         Test_Root & "test_39_case.hs",
         "csValues", "K",
         Handle);
      Test_Module
        ("module: case-sensitive types and constructors",
         Test_Root & "test_39_case.hs",
         "csTypes", "K",
         Handle);
      Test_Module
        ("module: case-sensitive classes and methods",
         Test_Root & "test_39_case.hs",
         "csClasses", "K",
         Handle);

      --  An infix definition's operands are whole patterns (issue #132)

      Test_Module
        ("module: infix definition: a constructor as the left operand",
         Test_Root & "test_41_infix_lhs.hs",
         "ilLeft", "K",
         Handle);
      Test_Module
        ("module: infix definition: a constructor as the right operand",
         Test_Root & "test_41_infix_lhs.hs",
         "ilRight", "K",
         Handle);
      Test_Module
        ("module: infix definition: a constructor before a backticked name",
         Test_Root & "test_41_infix_lhs.hs",
         "ilBacktick", "K",
         Handle);
      Test_Module
        ("module: infix definition: constructor patterns on both sides",
         Test_Root & "test_41_infix_lhs.hs",
         "ilBoth", "K",
         Handle);
      Test_Module
        ("module: infix definition: a definition applied inside parentheses",
         Test_Root & "test_41_infix_lhs.hs",
         "ilParen", "K",
         Handle);
      --  A type may be named before it is declared (issue #142)

      Test_Module
        ("module: types and synonyms named before their declarations",
         Test_Root & "test_40_type_scope.hs",
         "tsForward", "K",
         Handle);

      --  Pattern bindings in let, where and at top level (issue #112)

      Test_Module
        ("module: pattern binding: a tuple",
         Test_Root & "test_42_pattern_bindings.hs",
         "pbTuple", "K",
         Handle);
      Test_Module
        ("module: pattern binding: constructor and cons",
         Test_Root & "test_42_pattern_bindings.hs",
         "pbCons", "K",
         Handle);
      Test_Module
        ("module: pattern binding: a recursive result",
         Test_Root & "test_42_pattern_bindings.hs",
         "pbRecursive", "K",
         Handle);
      Test_Module
        ("module: pattern binding: an unused component is not forced",
         Test_Root & "test_42_pattern_bindings.hs",
         "pbLazily", "K",
         Handle);
      Test_Module
        ("module: pattern binding: at top level",
         Test_Root & "test_42_pattern_bindings.hs",
         "pbTopLevel", "K",
         Handle);

      --  Read and its instances (issue #90)

      Test_Module
        ("module: read: Int, a list and a Char",
         Test_Root & "test_44_read.hs",
         "rdBasic", "K",
         Handle);
      Test_Module
        ("module: read: a string with escapes",
         Test_Root & "test_44_read.hs",
         "rdStrings", "K",
         Handle);
      Test_Module
        ("module: read: Maybe and Either",
         Test_Root & "test_44_read.hs",
         "rdNested", "K",
         Handle);
      Test_Module
        ("module: read: a tuple",
         Test_Root & "test_44_read.hs",
         "rdTuples", "K",
         Handle);
      Test_Module
        ("module: read: reads leaves the rest",
         Test_Root & "test_44_read.hs",
         "rdPartial", "K",
         Handle);
      Test_Module
        ("module: read: lex",
         Test_Root & "test_44_read.hs",
         "rdLex", "K",
         Handle);
      Test_Module
        ("module: read: a module's own instance, and readList",
         Test_Root & "test_44_read.hs",
         "rdOwn", "K",
         Handle);
      Test_Module
        ("module: read: read after show",
         Test_Root & "test_44_read.hs",
         "rdRound", "K",
         Handle);

      --  Deriving Ord, Show, Enum and Bounded (issue #54)

      Test_Module
        ("module: deriving: Ord",
         Test_Root & "test_45_deriving.hs",
         "dvOrd", "K",
         Handle);
      Test_Module
        ("module: deriving: Show",
         Test_Root & "test_45_deriving.hs",
         "dvShow", "K",
         Handle);
      Test_Module
        ("module: deriving: Enum",
         Test_Root & "test_45_deriving.hs",
         "dvEnum", "K",
         Handle);
      Test_Module
        ("module: deriving: Bounded",
         Test_Root & "test_45_deriving.hs",
         "dvBounded", "K",
         Handle);
      Test_Module
        ("module: deriving: the Prelude's Ordering, and Int ranges",
         Test_Root & "test_45_deriving.hs",
         "dvPrelude", "K",
         Handle);

      --  Deriving Read (issue #154)

      Test_Module
        ("module: deriving Read: an enumeration",
         Test_Root & "test_46_deriving_read.hs",
         "drEnumeration", "K",
         Handle);
      Test_Module
        ("module: deriving Read: constructors with fields",
         Test_Root & "test_46_deriving_read.hs",
         "drFields", "K",
         Handle);
      Test_Module
        ("module: deriving Read: precedence",
         Test_Root & "test_46_deriving_read.hs",
         "drPrecedence", "K",
         Handle);
      Test_Module
        ("module: deriving Read: read after show",
         Test_Root & "test_46_deriving_read.hs",
         "drRoundTrip", "K",
         Handle);
      Test_Module
        ("module: deriving Read: a missing field",
         Test_Root & "test_46_deriving_read.hs",
         "drNoParse", "K",
         Handle);

      --  The rest of the Prelude functions and instances (issue #79)

      Test_Module
        ("module: prelude: Ord for lists, Maybe and Either",
         Test_Root & "test_48_prelude_functions.hs",
         "pfOrd", "K",
         Handle);
      Test_Module
        ("module: prelude: list functions",
         Test_Root & "test_48_prelude_functions.hs",
         "pfLists", "K",
         Handle);
      Test_Module
        ("module: prelude: lines, words, and span",
         Test_Root & "test_48_prelude_functions.hs",
         "pfText", "K",
         Handle);
      Test_Module
        ("module: prelude: div, mod, quot and rem",
         Test_Root & "test_48_prelude_functions.hs",
         "pfDivision", "K",
         Handle);
      Test_Module
        ("module: prelude: number functions",
         Test_Root & "test_48_prelude_functions.hs",
         "pfNumbers", "K",
         Handle);
      Test_Module
        ("module: prelude: sum and product at any Num",
         Test_Root & "test_48_prelude_functions.hs",
         "pfGeneric", "K",
         Handle);
      Test_Module
        ("module: prelude: until, asTypeOf and the operators",
         Test_Root & "test_48_prelude_functions.hs",
         "pfOther", "K",
         Handle);
      Test_Module
        ("module: prelude: seq on values with fields",
         Test_Root & "test_48_prelude_functions.hs",
         "pfStrict", "K",
         Handle);

      --  Tuples larger than pairs (issue #80)

      Test_Module
        ("module: a triple in a pattern",
         Test_Root & "test_27_tuples.hs",
         "tpSum3Value", "7",
         Handle);
      Test_Module
        ("module: a 7-tuple in a pattern",
         Test_Root & "test_27_tuples.hs",
         "tpSevenValue", "28",
         Handle);
      Test_Module
        ("module: a 15-tuple",
         Test_Root & "test_27_tuples.hs",
         "tpFifteen", "15",
         Handle);
      Test_Module
        ("module: a tuple constructor on its own",
         Test_Root & "test_27_tuples.hs",
         "tpBuilt", "7",
         Handle);
      Test_Module
        ("module: zip3",
         Test_Root & "test_27_tuples.hs",
         "tpZip3", "2",
         Handle);
      Test_Module
        ("module: zipWith3",
         Test_Root & "test_27_tuples.hs",
         "tpZipWith3", "56",
         Handle);
      Test_Module
        ("module: unzip3",
         Test_Root & "test_27_tuples.hs",
         "tpUnzip3", "2",
         Handle);
      Test_Module
        ("module: unzip is lazy",
         Test_Root & "test_27_tuples.hs",
         "tpUnzipLazy", "6",
         Handle);
      Test_Module
        ("module: Eq on triples (equal)",
         Test_Root & "test_27_tuples.hs",
         "tpEqual", "K",
         Handle);
      Test_Module
        ("module: Eq on triples (unequal)",
         Test_Root & "test_27_tuples.hs",
         "tpUnequal", "K I",
         Handle);
      Test_Module
        ("module: Ord on triples",
         Test_Root & "test_27_tuples.hs",
         "tpLess", "K",
         Handle);
      Test_Module
        ("module: compare on pairs",
         Test_Root & "test_27_tuples.hs",
         "tpCompare", "K",
         Handle);
      Test_Module
        ("module: max on pairs",
         Test_Root & "test_27_tuples.hs",
         "tpMax", "K",
         Handle);
      Test_Module
        ("module: Show on nested tuples",
         Test_Root & "test_27_tuples.hs",
         "tpShown", "K",
         Handle);
      Test_Module
        ("module: Eq on 7-tuples",
         Test_Root & "test_27_tuples.hs",
         "tpSevenEq", "K",
         Handle);
      Test_Module
        ("module: a two-predicate instance context (same)",
         Test_Root & "test_27_tuples.hs",
         "tpTwoSame", "K",
         Handle);
      Test_Module
        ("module: a two-predicate instance context (different)",
         Test_Root & "test_27_tuples.hs",
         "tpTwoDifferent", "K I",
         Handle);
      Test_Module
        ("module: Bounded pairs",
         Test_Root & "test_27_tuples.hs",
         "tpBoundedPair", "K",
         Handle);
      Test_Module
        ("module: Bounded nested tuples",
         Test_Root & "test_27_tuples.hs",
         "tpBoundedNested", "K",
         Handle);
      Test_Module
        ("module: a Bounded 7-tuple",
         Test_Root & "test_27_tuples.hs",
         "tpBoundedSeven", "K",
         Handle);

      Test_Module
        ("module: instance omits a defaulted method (equal)",
         Test_Root & "test_17_default_method.hs",
         "Foo 1 /= Foo 1", "K I",
         Handle);

      --  Phase 3: IO module tests
      --  Minimal IO

      Test_Module_Action
        ("module: IO return",
         Test_Root & "test_05_io_return.hs",
         "main", "I",
         Handle);

      --  IO with putChar

      Test_Module_Action
        ("module: IO putChar",
         Test_Root & "test_06_io_putchar.hs",
         "main", "I",
         Handle);

      --  IO with putStr

      Test_Module_Action
        ("module: IO putStr",
         Test_Root & "test_07_io_putstr.hs",
         "main", "I",
         Handle);

      --  Do notation

      Test_Module_Action
        ("module: do notation",
         Test_Root & "test_08_do_notation.hs",
         "main", "I",
         Handle);

      --  ($) and (++) operators

      Test_Module_Action
        ("module: ($) and (++)",
         Test_Root & "test_09_dollar_concat.hs",
         "main", "I",
         Handle);

      --  Tuples in IO context

      Test_Module_Action
        ("module: tuples in IO",
         Test_Root & "test_10_tuples.hs",
         "main", "I",
         Handle);

      --  mapM_ with list

      Test_Module_Action
        ("module: mapM_",
         Test_Root & "test_11_mapM.hs",
         "main", "I",
         Handle);

      --  Full test (near RunTests complexity)

      Test_Module_Action
        ("module: full integration",
         Test_Root & "test_12_full.hs",
         "main", "I",
         Handle);

      --  Phase 4: Handle API tests (--main path)
      --  These use the same code path as
      --  bin/leander --main=<file>

      Test_Main
        ("--main: IO return",
         Test_Root & "test_05_io_return.hs");
      Test_Main
        ("--main: do notation",
         Test_Root & "test_08_do_notation.hs");
      Test_Main
        ("--main: ($) and (++)",
         Test_Root & "test_09_dollar_concat.hs");
      Test_Main
        ("--main: mapM_",
         Test_Root & "test_11_mapM.hs");
      Test_Main
        ("--main: full integration",
         Test_Root & "test_12_full.hs");
      Test_Main
        ("--main: RunTests",
         "./share/leander/tests/RunTests.hs");
      Test_Main
        ("--main: the installed library modules in IO",
         Test_Root & "test_59_standard_modules.hs");

      --  Cross-module imports. UseShapes names Shapes, which sits beside
      --  it; UseData names Data.Tally, which is Data/Tally.hs under the same
      --  directory. Both exercise a whole module being loaded and imported
      --  partway through the importer's own parse.

      Test_Module
        ("module: a function imported from another module",
         Modules_Root & "UseShapes.hs",
         "area (Square 4)", "16",
         Handle);

      Test_Module
        ("module: a constructor imported from another module",
         Modules_Root & "UseShapes.hs",
         "area (Circle 2)", "12",
         Handle);

      Test_Module
        ("module: a record type's labels come with T(..)",
         Modules_Root & "UseRecords.hs",
         "recX recordsPoint", "1",
         Handle);

      Test_Module
        ("module: an imported record is updated and matched",
         Modules_Root & "UseRecords.hs",
         "recordsMoved", "5",
         Handle);

      Test_Module
        ("module: a dotted module name is imported from a subdirectory",
         Modules_Root & "UseData.hs",
         "doubled", "42",
         Handle);

      --  Every import shape the grammar accepts, in one module. "tally"
      --  comes in through the import list that names it; "area" is
      --  hidden and the qualified import contributes nothing unqualified,
      --  so this also checks that a restricted import still lets the
      --  module compile around what it did bring in.
      Test_Module
        ("module: qualified, aliased and selective imports all parse",
         Modules_Root & "AllForms.hs",
         "value", "6",
         Handle);

      Test_Module
        ("module: a qualified function name",
         Modules_Root & "Qualified.hs",
         "qualSquareArea", "25",
         Handle);

      Test_Module
        ("module: a qualified constructor and type name",
         Modules_Root & "Qualified.hs",
         "qualCircleArea", "27",
         Handle);

      --  A class named by a qualified name in a context (#209).
      Test_Module
        ("module: qualified classes in a signature's context",
         Modules_Root & "QualifiedClassContext.hs",
         "qccBool", "17",
         Handle);
      Test_Module
        ("module: qualified classes in an instance's context",
         Modules_Root & "QualifiedClassContext.hs",
         "qccInstances", "K",
         Handle);

      --  A module's own declaration wins over an import of the same
      --  name, and the imported one is still reachable by qualifier --
      --  the two are under different keys once the import has renamed
      --  Tagged's own names.
      Test_Module
        ("module: a constructor pattern through a qualified import",
         Modules_Root & "QualifiedLink.hs",
         "qlSquare", "16",
         Handle);

      Test_Module
        ("module: a nullary constructor through a qualified import",
         Modules_Root & "QualifiedLink.hs",
         "qlDot", "0",
         Handle);

      Test_Module
        ("module: a class method through a qualified import",
         Modules_Root & "QualifiedLink.hs",
         "qlSize", "31",
         Handle);

      Test_Module
        ("module: a qualified import's patterns, one import further",
         Modules_Root & "UseQualifiedLink.hs",
         "uqlArea", "25",
         Handle);

      Test_Module
        ("module: a qualified import's class, one import further",
         Modules_Root & "UseQualifiedLink.hs",
         "uqlSize", "21",
         Handle);

      Test_Module
        ("module: a local declaration shadows an imported name",
         Modules_Root & "Shadowing.hs",
         "mine", "2",
         Handle);

      Test_Module
        ("module: the shadowed import is still reachable qualified",
         Modules_Root & "Shadowing.hs",
         "theirs", "1",
         Handle);

      --  Two modules declare the same names, and one declares names the
      --  Prelude declares too.  Each module's code reaches its own (#166).
      Test_Module
        ("module: two modules declare helper: the first's own",
         Modules_Root & "SameNameA.hs",
         "sameA", "12",
         Handle);
      Test_Module
        ("module: two modules declare helper: the second's own",
         Modules_Root & "SameNameB.hs",
         "sameB", "40",
         Handle);
      Test_Module
        ("module: an importer reaches each module's helper",
         Modules_Root & "UseSameNames.hs",
         "useSame", "K",
         Handle);
      --  A fixity belongs to its operator, and comes with it through an
      --  import, qualified or not, and only with it (#164).
      Test_Module
        ("module: each operator parses by its own fixity",
         Modules_Root & "UseFixities.hs",
         "useFixities", "K",
         Handle);
      --  A synonym is a type name: two modules' synonyms of one name are
      --  two synonyms, and each comes only with its import (#164).
      Test_Module
        ("module: each import brings in its own synonym",
         Modules_Root & "UseSynonyms.hs",
         "useSynonyms", "K",
         Handle);
      --  A qualified operator is an operator, with its own fixity, infix
      --  as well as in a section (#165).
      Test_Module
        ("module: qualified operators infix",
         Modules_Root & "UseQualifiedOps.hs",
         "useQualifiedInfix", "K",
         Handle);
      Test_Module
        ("module: qualified names in backticks",
         Modules_Root & "UseQualifiedOps.hs",
         "useQualifiedTicks", "K",
         Handle);
      Test_Module
        ("module: qualified operators in sections",
         Modules_Root & "UseQualifiedOps.hs",
         "useQualifiedSections", "K",
         Handle);
      --  A module may qualify its own names with its own (#221).
      Test_Module
        ("module: names qualified with the module's own name",
         Modules_Root & "SelfQual.hs",
         "selfQualValues", "K",
         Handle);
      Test_Module
        ("module: a module's own lookup uses the Prelude's",
         Modules_Root & "OwnPreludeNames.hs",
         "ownLookup", "K",
         Handle);
      Test_Module
        ("module: Prelude.lookup beside a module's own lookup",
         Modules_Root & "OwnPreludeNames.hs",
         "ownPrelude", "K",
         Handle);
      Test_Module
        ("module: a module's own isSpace",
         Modules_Root & "OwnPreludeNames.hs",
         "ownIsSpace", "K",
         Handle);
      Test_Module
        ("module: the Prelude's words keeps the Prelude's isSpace",
         Modules_Root & "OwnPreludeNames.hs",
         "ownWords", "K",
         Handle);
      Test_Module
        ("module: a module's own (++) beside (Prelude.++)",
         Modules_Root & "OwnPreludeNames.hs",
         "ownOperator", "K",
         Handle);

      Test_Module
        ("module: a qualified-only import is usable through its alias",
         Modules_Root & "Enforced.hs",
         "enforcedArea", "12",
         Handle);

      --  An export list restricts what an importer may name, while the
      --  exporting module still uses its own unexported names freely:
      --  Hidden exports only "visible", which is "secret + 1".
      Test_Module
        ("module: an exported name crosses the boundary",
         Modules_Root & "UseHidden.hs",
         "throughExport", "42",
         Handle);

      --  A type and a value of the same name are exported separately
      --  (issue #140): Abstract exports the type Box without its
      --  constructor Box, and the constructor Pack without a type Pack.
      Test_Module
        ("module: a type exported alone is usable through its functions",
         Modules_Root & "UseAbstract.hs",
         "uaValue", "42",
         Handle);
      Test_Module
        ("module: a constructor exported under a type's name is usable",
         Modules_Root & "UseAbstract.hs",
         "uaPacked", "7",
         Handle);

      --  An import list keeps types and values apart too (issue #144):
      --  Pair exports a type and a constructor that are both Pair.
      Test_Module
        ("module: importing a type alone still reaches its constructor "
         & "qualified",
         Modules_Root & "UsePairType.hs",
         "uptValue", "K",
         Handle);
      Test_Module
        ("module: hiding a type leaves the rest of the module",
         Modules_Root & "UsePairHiding.hs",
         "uphValue", "K",
         Handle);
      Test_Module
        ("module: a hidden type is still reachable qualified",
         Modules_Root & "UsePairQualifiedType.hs",
         "upqValue", "K",
         Handle);

      Test_Main
        ("--main: a module that imports another",
         Modules_Root & "UseShapes.hs");

      --  "Shape(..)" in an import list has to expand to the type's
      --  constructors, which only the exporting module can name.
      Test_Module
        ("module: an import list expands T(..) to its constructors",
         Modules_Root & "WellFormed.hs",
         "wellFormedArea", "11",
         Handle);

      --  A class exports its methods the same way a data type exports
      --  its constructors, by "(..)" or by naming them.
      Test_Module
        ("module: a class exported with (..) brings its methods",
         Modules_Root & "UseClassy.hs",
         "viaWildcard", "7",
         Handle);

      Test_Module
        ("module: a class exporting only some methods",
         Modules_Root & "UseClassy.hs",
         "viaNamedMethod", "5",
         Handle);

      --  An imported class's defaults are compiled once, by the module
      --  that declares the class, in its own scope (issue #122).

      Test_Module
        ("module: an imported default uses a helper its module hides",
         Modules_Root & "UseGreeting.hs",
         "ugGreetBool", "K",
         Handle);
      Test_Module
        ("module: an instance here uses an imported default",
         Modules_Root & "UseGreeting.hs",
         "ugGreetPet", "K",
         Handle);
      Test_Module
        ("module: an imported default whose helper is exported",
         Modules_Root & "UseGreeting.hs",
         "ugHailPet", "K",
         Handle);
      Test_Module
        ("module: instances here use the Prelude's defaults",
         Modules_Root & "UseGreeting.hs",
         "ugDefaults", "K",
         Handle);
      Test_Module
        ("module: an instance here uses showList's default",
         Modules_Root & "UseGreeting.hs",
         "ugShowList", "K",
         Handle);

      --  The control for everything below: a module doing correctly what
      --  each rejection case does wrongly. Without it those cases could
      --  all be passing on error state left behind by something else.
      Test_Module_Clean
        ("module: a well-formed module reports no errors",
         Modules_Root & "WellFormed.hs");

      --  Programs that must be rejected. Each fixture has a module name
      --  no other uses, because Loaded_Module_Map is global.
      Test_Module_Fails
        ("module: an unknown module is rejected",
         Modules_Root & "bad/BadUnknown.hs");

      Test_Module_Fails
        ("module: an import cycle is rejected",
         Modules_Root & "bad/BadCycleA.hs");

      Test_Module_Fails
        ("module: a re-export of a module not imported is rejected",
         Modules_Root & "bad/BadReExport.hs");

      --  An explicit Prelude import replaces the implicit one (#163).
      Test_Module_Fails
        ("module: a name hidden from the Prelude is out of scope",
         Modules_Root & "bad/BadHiddenPrelude.hs");

      Test_Module_Fails
        ("module: import Prelude () brings in nothing",
         Modules_Root & "bad/BadEmptyPrelude.hs");

      --  The Prelude withholds runIO, which is unsafePerformIO: a module
      --  names it neither bare nor qualified (#256).
      Test_Module_Fails
        ("module: runIO is not exported",
         Modules_Root & "bad/BadRunIO.hs");

      Test_Module_Fails
        ("module: Prelude.runIO is not exported",
         Modules_Root & "bad/BadRunIOQualified.hs");

      --  A type variable defaulting cannot resolve is an error, not a
      --  dictionary missing at link time (#158).
      Test_Module_Fails
        ("module: an ambiguous type variable is reported",
         Modules_Root & "bad/BadAmbiguous.hs");

      --  An empty default declaration leaves it ambiguous, and one whose
      --  types are not numeric, or that is not the only one, is an error
      --  (#85).
      Test_Module_Fails
        ("module: default () turns defaulting off",
         Test_Root & "test_78_default_none.hs");
      Test_Module_Fails
        ("module: a default type that is not an instance of Num",
         Test_Root & "test_78_default_not_num.hs");
      Test_Module_Fails
        ("module: two default declarations",
         Test_Root & "test_78_default_twice.hs");

      --  Either has no MonadFail instance (#180).
      Test_Module_Fails
        ("module: a bind that can fail needs MonadFail",
         Modules_Root & "bad/BadMonadFail.hs");

      Test_Module_Fails
        ("module: a synonym hidden from the Prelude is out of scope",
         Modules_Root & "bad/BadHiddenSynonym.hs");

      Test_Module_Fails
        ("module: a qualified operator its module lacks is reported",
         Modules_Root & "bad/BadQualifiedOperator.hs");

      Test_Module_Fails
        ("module: a built-in type is only the Prelude's to qualify",
         Modules_Root & "bad/BadQualifiedPrimitive.hs");

      Test_Module_Fails
        ("module: a missing name qualified by its own module is reported",
         Modules_Root & "bad/BadSelfQualified.hs");

      --  Layout ends an import at the start of the next line (#228).
      Test_Module
        ("module: a declaration after an import starts with '(' or as",
         Modules_Root & "ImportThenOperator.hs",
         "importThenOperator", "K",
         Handle);

      Test_Module_Fails
        ("module: a qualified Prelude import brings in nothing bare",
         Modules_Root & "bad/BadQualifiedPrelude.hs");

      Test_Module_Clean
        ("module: a module hiding a Prelude name loads cleanly",
         Modules_Root & "HidesPrelude.hs");

      Test_Module_Clean
        ("module: a module importing the Prelude qualified loads cleanly",
         Modules_Root & "QualifiedPrelude.hs");

      Test_Module
        ("module: hiding a Prelude name leaves the module its own",
         Modules_Root & "HidesPrelude.hs",
         "hidesOwn", "K",
         Handle);

      Test_Module
        ("module: a hidden Prelude name is still there qualified",
         Modules_Root & "HidesPrelude.hs",
         "hidesQualified", "K",
         Handle);

      Test_Module
        ("module: Prelude names through a qualified import",
         Modules_Root & "QualifiedPrelude.hs",
         "qpSum", "K",
         Handle);

      Test_Module
        ("module: list syntax under a qualified Prelude import",
         Modules_Root & "QualifiedPrelude.hs",
         "qpList", "K",
         Handle);

      Test_Module
        ("module: tuple and unit syntax under a qualified Prelude import",
         Modules_Root & "QualifiedPrelude.hs",
         "qpTuple", "K",
         Handle);

      Test_Module_Clean
        ("module: an export list naming imported entities loads cleanly",
         Modules_Root & "ReNamed.hs");

      Test_Module_Clean
        ("module: an export list with module M loads cleanly",
         Modules_Root & "ReModule.hs");

      Test_Module_Clean
        ("module: module M naming an alias loads cleanly",
         Modules_Root & "ReAliased.hs");

      Test_Module_Clean
        ("module: module M naming this module loads cleanly",
         Modules_Root & "ReSelf.hs");

      Test_Module_Clean
        ("module: module M after a selective import loads cleanly",
         Modules_Root & "ReOnly.hs");

      Test_Module_Clean
        ("module: a module using re-exported names loads cleanly",
         Modules_Root & "UseReExports.hs");

      Test_Module
        ("module: a module with no export list still exports its own",
         Modules_Root & "UseReExports.hs",
         "useReNone", "8",
         Handle);

      Test_Module
        ("module: imported names in an export list are re-exported",
         Modules_Root & "UseReExports.hs",
         "useReNamed", "12",
         Handle);

      Test_Module
        ("module: a re-exported name, qualified by the re-exporter",
         Modules_Root & "UseReExports.hs",
         "useReNamedQualified", "7",
         Handle);

      Test_Module
        ("module: module M re-exports its import, reached qualified",
         Modules_Root & "UseReExports.hs",
         "useReModule", "148",
         Handle);

      Test_Module
        ("module: module M names an import by its alias",
         Modules_Root & "UseReExports.hs",
         "useReAliased", "99",
         Handle);

      Test_Module
        ("module: module M names this module itself",
         Modules_Root & "UseReExports.hs",
         "useReSelf", "3",
         Handle);

      Test_Module_Fails
        ("module: an import is not passed on without a re-export",
         Modules_Root & "bad/BadNotReExported.hs");

      Test_Module_Fails
        ("module: module M passes on only what was in scope",
         Modules_Root & "bad/BadReOnlyHidden.hs");

      Test_Module_Fails
        ("module: a re-export is not reached through its origin's name",
         Modules_Root & "bad/BadReExportOrigin.hs");


      Test_Module_Fails
        ("module: exporting an undeclared name is rejected",
         Modules_Root & "bad/BadExportName.hs");

      Test_Module_Fails
        ("module: an unqualified use of a qualified import is rejected",
         Modules_Root & "bad/BadQualified.hs");

      Test_Module_Fails
        ("module: naming a non-exported import is rejected",
         Modules_Root & "bad/BadHiddenName.hs");

      Test_Module_Fails
        ("module: naming a non-exported class method is rejected",
         Modules_Root & "bad/BadClassMethod.hs");

      Test_Module_Fails
        ("module: the constructor of a type exported alone is rejected",
         Modules_Root & "bad/BadAbstractCon.hs");

      Test_Module_Fails
        ("module: that constructor is rejected behind a qualifier too",
         Modules_Root & "bad/BadAbstractQualified.hs");

      Test_Module_Fails
        ("module: exporting a constructor as though a type is rejected",
         Modules_Root & "bad/BadExportCon.hs");

      Test_Module_Fails
        ("module: importing a type alone does not import its constructor",
         Modules_Root & "bad/BadImportTypeOnly.hs");

      Test_Module_Fails
        ("module: hiding a type hides a constructor of that name",
         Modules_Root & "bad/BadHidingCon.hs");

      --  A type name has to name a type in scope (issue #142)

      Test_Module_Fails
        ("module: an unknown type in a signature is rejected",
         Modules_Root & "bad/BadUnknownType.hs");

      Test_Module_Fails
        ("module: an unknown type in a constructor field is rejected",
         Modules_Root & "bad/BadUnknownField.hs");

      Test_Module_Fails
        ("module: an unknown type in an instance head is rejected",
         Modules_Root & "bad/BadUnknownInstance.hs");

      Test_Module_Fails
        ("module: a type the module does not export is rejected",
         Modules_Root & "bad/BadHiddenType.hs");

      Test_Module_Fails
        ("module: an abstract type's labels are not exported",
         Modules_Root & "bad/BadHiddenLabel.hs");

      Test_Module_Fails
        ("module: exporting a constructor alone leaves out its labels",
         Modules_Root & "bad/BadUnlistedLabel.hs");

      Test_Module_Fails
        ("module: a type an import hides is rejected",
         Modules_Root & "bad/BadHidingType.hs");

      Test_Module_Fails
        ("module: an import after other declarations is rejected",
         Modules_Root & "bad/BadLateImport.hs");

      Test_Module_Reports
        ("module: deriving Enum for a type with fields is reported",
         Test_Root & "test_45_bad_enum.hs");

      Test_Module_Reports
        ("module: deriving Bounded for a type it cannot bound is reported",
         Test_Root & "test_45_bad_bounded.hs");

      Test_Module_Reports
        ("module: showing a function is reported",
         Test_Root & "test_49_show_function.hs");

      Test_Module_Reports
        ("module: a missing instance is reported against its binding",
         Test_Root & "test_49_missing_instance.hs",
         Only =>
           "test_49_missing_instance.hs:11:22: no instance for "
         & "Eq (NoEqHere,Char), needed by miThird");

      Test_Module_Reports
        ("module: an unknown escape is reported",
         Test_Root & "test_22_bad_escape.hs");

      Test_Module_Reports
        ("module: a character literal cut off by the line end is reported",
         Test_Root & "test_22_unterminated_char.hs");

      Test_Module_Reports
        ("module: an instance without its superclass's instance is reported",
         Test_Root & "test_33_missing_superclass.hs");

      --  A syntax error partway through a module (issue #113)

      Test_Module_Reports
        ("module: a syntax error inside a declaration is reported",
         Test_Root & "test_35_syntax_error.hs");
      Test_Module_Reports
        ("module: importing a module with a syntax error is reported",
         Test_Root & "test_35_imports_syntax_error.hs");

      --  Explicit signatures are checked against their bodies (issue #83)

      Test_Module_Reports
        ("module: a signature more general than its body is reported",
         Test_Root & "test_26_too_general.hs");
      Test_Module_Reports
        ("module: a body that merges two signature variables is reported",
         Test_Root & "test_26_shared_variables.hs");
      Test_Module_Reports
        ("module: a context too weak for the body is reported",
         Test_Root & "test_26_context_too_weak.hs");
      Test_Module_Reports
        ("module: a context about one variable does not cover another",
         Test_Root & "test_26_context_other_variable.hs");
      Test_Module_Reports
        ("module: a local signature is checked",
         Test_Root & "test_26_local_signature.hs");
      Test_Module_Reports
        ("module: a branch of the wrong type is reported",
         Test_Root & "test_26_last_shaped.hs");

      Test_Module_Clean
        ("module: signatures their bodies satisfy are accepted",
         Test_Root & "test_26_signatures_clean.hs");

      --  Minimal crash reproducer:
      --  a module-level binding that uses (==)
      --  causes a stack underflow in the SKI machine
      --  because the type class dictionary is not
      --  resolved during elaboration

      Test_Main
        ("--main: x = 1 == 1",
         Test_Root & "test_13_minimal_crash.hs");

      Test_Main
        ("--main: operator declaration",
         Test_Root & "Test14_Operators.hs");

      Test_Main
        ("--main: operator declaration",
         Test_Root & "Test15_ConcatOp.hs");

      --  Phase 5: Foreign string marshalling roundtrip.
      --  Set_Slot (String) -> Receive_Value (builds the SKI cons list)
      --  -> Send_Value (walks the spine back) -> Get_Slot (String).
      --  The Haskell-level suites never reach this FFI path, which is why
      --  the off-by-one in Receive_Value's cons build went undetected.

      declare
         FH : constant Leander.Handles.Reference :=
                Leander.Handles.Create (256 * 1024, null);

         procedure Roundtrip (Label, S : String);

         ---------------
         -- Roundtrip --
         ---------------

         procedure Roundtrip (Label, S : String) is
         begin
            FH.Set_Slot (1, S);
            declare
               Marshalled : constant Skit.Object := FH.Receive_Value (1);
            begin
               FH.Send_Value (2, Leander.String_Type, Marshalled);
            end;
            Test (Label, S, FH.Get_Slot (2));
         exception
            when E : others =>
               Error (Label, Ada.Exceptions.Exception_Message (E));
         end Roundtrip;

      begin
         Roundtrip ("foreign string roundtrip (empty)", "");
         Roundtrip ("foreign string roundtrip (one char)", "x");
         Roundtrip ("foreign string roundtrip (hello)", "hello");
         FH.Close;
      end;

      Leander.Syntax.Prune;

      Handle.Close;

   end Run_Tests;

end Leander.Tests.Integration;
