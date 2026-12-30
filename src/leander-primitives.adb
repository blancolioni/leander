with Ada.Characters.Handling;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;
with Interfaces;
with Leander.Doubles;
with Leander.Handles;
with Leander.IO;
with Skit.Combinators;
with Skit.Compiler;
with Skit.Parser;
with Skit.Terms;

package body Leander.Primitives is

   use Skit;

   type Integer_Function is
     (Add, Sub, Mul, Divide, Modulus, Leq,
      Bit_And, Bit_Or, Bit_Xor, Shift_Left, Shift_Right);
   --  The bitwise functions work on an Int's two's complement word, in 32
   --  bits: To_Object wraps the result to the payload width, which a
   --  shift left needs, and which and, or, xor and a shift right of a
   --  value already in range never change (#214).

   pragma Compile_Time_Error
     (Integer'Size /= 32, "bitwise primitives assume a 32-bit Integer");

   function Wrap (X : Long_Long_Integer) return Integer;
   --  X as an Int: wrapped to Min_Integer .. Max_Integer, as two's
   --  complement arithmetic of the payload's width does.  Add, Sub, Mul
   --  and Divide compute in Long_Long_Integer and wrap the result, so they
   --  wrap rather than raise in both representations, where an Int is
   --  only as wide as Integer, or a product overflows it (#258).

   function Wrap (X : Long_Long_Integer) return Integer is
      Low  : constant Long_Long_Integer := Min_Integer;
      Size : constant Long_Long_Integer := Max_Integer - Min_Integer + 1;
   begin
      return Integer ((X - Low) mod Size + Low);
   end Wrap;

   function To_Word is
     new Ada.Unchecked_Conversion (Integer, Interfaces.Unsigned_32);
   function To_Int is
     new Ada.Unchecked_Conversion (Interfaces.Unsigned_32, Integer);

   type Integer_Evaluator (Fn : Integer_Function) is
     new Primitive_Evaluator_Interface with
       record
         null;
       end record;

   overriding function Argument_Count
     (This : Integer_Evaluator)
      return Natural
   is (2);

   overriding function Argument_Modes
     (This : Integer_Evaluator)
      return Argument_Mode_Array
   is ([Strict, Strict]);

   overriding function Evaluate
     (This      : Integer_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   type Double_Function is
     (Add, Sub, Mul, Divide, Equal, Leq, Power, Arc_Tangent, Scale,
      Negate, From_Int, Truncate, Whole, Exponent);
   --  Arithmetic and comparison on Doubles (#85). Leander.Doubles says
   --  what division by zero, infinities and NaNs do. Truncate gives an
   --  Int, and Whole the same as a Double, which has no limit. Scale takes
   --  an Int, the power of two, and Exponent gives one.

   subtype Binary_Double_Function is Double_Function range Add .. Scale;

   type Double_Evaluator (Fn : Double_Function) is
     new Primitive_Evaluator_Interface with
       record
         null;
       end record;

   overriding function Argument_Count
     (This : Double_Evaluator)
      return Natural
   is (if This.Fn in Binary_Double_Function then 2 else 1);

   overriding function Argument_Modes
     (This : Double_Evaluator)
      return Argument_Mode_Array
   is ([1 .. This.Argument_Count => Strict]);

   overriding function Evaluate
     (This      : Double_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   type Elementary_Evaluator
     (Fn : Leander.Doubles.Elementary_Function) is
     new Primitive_Evaluator_Interface with
       record
         null;
       end record;
   --  #doubleExp, #doubleLog and the rest: a function of one Double.

   overriding function Argument_Count
     (This : Elementary_Evaluator)
      return Natural
   is (1);

   overriding function Argument_Modes
     (This : Elementary_Evaluator)
      return Argument_Mode_Array
   is ([1 => Strict]);

   overriding function Evaluate
     (This      : Elementary_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   type Show_Double_Evaluator is
     new Primitive_Evaluator_Interface with
       record
         Machine : Skit.Handles.Handle;
       end record;
   --  #doubleShow x: the String that show gives for x. It builds a list,
   --  so it needs the machine.

   overriding function Argument_Count
     (This : Show_Double_Evaluator)
      return Natural
   is (1);

   overriding function Argument_Modes
     (This : Show_Double_Evaluator)
      return Argument_Mode_Array
   is ([1 => Strict]);

   overriding function Evaluate
     (This      : Show_Double_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   type General_Evaluator_Fn is access
     function (Handle : Leander.Handles.Reference;
               Arguments : Object_Array)
               return Object;

   type Evaluator (Arg_Count : Natural) is
     new Primitive_Evaluator_Interface with
      record
         Modes : Argument_Mode_Array (1 .. Arg_Count);
         Fn    : General_Evaluator_Fn;
      end record;

   overriding function Argument_Count
     (This : Evaluator)
      return Natural
   is (This.Arg_Count);

   overriding function Argument_Modes
     (This : Evaluator)
      return Argument_Mode_Array
   is (This.Modes);

   overriding function Evaluate
     (This      : Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object;

   pragma Warnings (Off);
   function Evaluate_Equal
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is (To_Object
       (if Arguments (1) = Arguments (2)
          then 1 else 0));

   function Evaluate_Choose
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object
   is (if Arguments (1) = To_Object (0)
       then Arguments (2)
       else Arguments (3));

   function Evaluate_Seq
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object
   is (Arguments (2));

   function Evaluate_Putchar
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;

   --  Input and files (#89).  Each takes the world token first, strictly,
   --  so that it happens after the effects before it.

   function Evaluate_Getchar
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #getChar world handle: the next character's code, or -1.

   function Evaluate_Path_Char
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #pathChar ch count: add ch to the path the next #openFile uses,
   --  starting a new one when count is 0; count + 1.

   Number_Text : Ada.Strings.Unbounded.Unbounded_String;
   --  The number the next #doubleRead reads.

   function Evaluate_Number_Char
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #doubleChar ch count: add ch to Number_Text, starting a new one when
   --  count is 0; count + 1.

   function Evaluate_Read_Double
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #doubleRead count: the Double that Number_Text writes. count is only
   --  there so that the characters are sent first.

   function Evaluate_Open
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #openFile world mode: open the path collected so far for reading
   --  (0), writing (1) or appending (2); the file's handle, or -1 if there
   --  is no such file and -2 if it may not be opened.

   function Evaluate_Close
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;
   --  #closeFile world handle: world + 1.

   function Evaluate_Trace
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array) return Object;

   pragma Warnings (On);

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Integer_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
      use type Interfaces.Unsigned_32;
      X : constant Integer := To_Integer (Arguments (1));
      Y : constant Integer := To_Integer (Arguments (2));
      Z : constant Integer :=
            (case This.Fn is
                when Add =>
                  Wrap (Long_Long_Integer (X) + Long_Long_Integer (Y)),
                when Sub =>
                  Wrap (Long_Long_Integer (X) - Long_Long_Integer (Y)),
                when Mul =>
                  Wrap (Long_Long_Integer (X) * Long_Long_Integer (Y)),
                when Divide =>
                  Wrap (Long_Long_Integer (X) / Long_Long_Integer (Y)),
                when Modulus => X mod Y,
                when Leq => (if X <= Y then 1 else 0),
                when Bit_And => To_Int (To_Word (X) and To_Word (Y)),
                when Bit_Or => To_Int (To_Word (X) or To_Word (Y)),
                when Bit_Xor => To_Int (To_Word (X) xor To_Word (Y)),
                --  A count of 32 or more shifts every bit out. Data.Bits
                --  rejects a negative count before it gets here; one that
                --  does shifts nothing.
                when Shift_Left =>
                  (if Y <= 0 then X
                   elsif Y >= 32 then 0
                   else To_Int (Interfaces.Shift_Left (To_Word (X), Y))),
                when Shift_Right =>
                  (if Y <= 0 then X
                   elsif Y >= 32 then (if X < 0 then -1 else 0)
                   else To_Int
                          (Interfaces.Shift_Right_Arithmetic
                             (To_Word (X), Y))));
   begin
      return To_Object (Z);
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
   begin
      return This.Fn (Leander.Handles.Reference (User_Data),
                      Arguments);
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   pragma Validity_Checks (Off);
   --  An infinity or a NaN is invalid data to -gnatVa.

   overriding function Evaluate
     (This      : Double_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
      use Leander.Doubles;

      function X return Long_Float is (To_Double (Arguments (1)));
      function Y return Long_Float is (To_Double (Arguments (2)));
      function Flag (Value : Boolean) return Object
      is (Skit.To_Object (Integer'(if Value then 1 else 0)));
   begin
      return (case This.Fn is
                 when Add      => From_Double (X + Y),
                 when Sub      => From_Double (X - Y),
                 when Mul      => From_Double (X * Y),
                 when Divide   => From_Double (X / Y),
                 when Equal    => Flag (X = Y),
                 when Leq      => Flag (X <= Y),
                 when Negate   => From_Double (-X),
                 when From_Int =>
                   From_Double (Long_Float (To_Integer (Arguments (1)))),
                 when Truncate => Skit.To_Object (Truncate (X)),
                 when Whole    => From_Double (Whole_Part (X)),
                 when Power    => From_Double (Power (X, Y)),
                 when Arc_Tangent => From_Double (Arc_Tangent (X, Y)),
                 when Scale    =>
                   From_Double (Scale (X, To_Integer (Arguments (2)))),
                 when Exponent => Skit.To_Object (Exponent (X)));
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Elementary_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
      use Leander.Doubles;
   begin
      return From_Double (Apply (This.Fn, To_Double (Arguments (1))));
   end Evaluate;

   --------------
   -- Evaluate --
   --------------

   overriding function Evaluate
     (This      : Show_Double_Evaluator;
      User_Data : access Skit.User_Data_Interface'Class;
      Arguments : Object_Array)
      return Object
   is
      Text : constant String :=
               Leander.Doubles.Show
                 (Leander.Doubles.To_Double (Arguments (1)));
      H    : Skit.Handles.Handle renames This.Machine;
   begin
      --  #cons c1 (#cons c2 ... K), built on the stack, where a collection
      --  finds it.
      for Ch of Text loop
         H.Push (H.Lookup ("#cons"));
         H.Push (Skit.To_Object (Character'Pos (Ch)));
         H.Apply;
      end loop;
      H.Push (Skit.Combinators.K);
      for Ch of Text loop
         H.Apply;
      end loop;
      return H.Pop;
   end Evaluate;

   pragma Validity_Checks (On);

   ----------------------
   -- Evaluate_Putchar --
   ----------------------

   function Evaluate_Putchar
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
      File : constant Natural := To_Integer (Arguments (2));
      Code : constant Natural := To_Integer (Arguments (3));
   begin
      Handle.IO.Put (File, Wide_Wide_Character'Val (Code));
      return To_Object (To_Integer (Arguments (1)) + 1);
   end Evaluate_Putchar;

   --------------------
   -- Evaluate_Close --
   --------------------

   function Evaluate_Close
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
   begin
      Handle.IO.Close (To_Integer (Arguments (2)));
      return To_Object (To_Integer (Arguments (1)) + 1);
   end Evaluate_Close;

   ----------------------
   -- Evaluate_Getchar --
   ----------------------

   function Evaluate_Getchar
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
   begin
      return To_Object (Handle.IO.Get (To_Integer (Arguments (2))));
   end Evaluate_Getchar;

   --------------------------
   -- Evaluate_Number_Char --
   --------------------------

   function Evaluate_Number_Char
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
      pragma Unreferenced (Handle);
      Count : constant Integer := To_Integer (Arguments (2));
   begin
      if Count = 0 then
         Number_Text := Ada.Strings.Unbounded.Null_Unbounded_String;
      end if;
      Ada.Strings.Unbounded.Append
        (Number_Text, Character'Val (To_Integer (Arguments (1))));
      return To_Object (Count + 1);
   end Evaluate_Number_Char;

   -------------------
   -- Evaluate_Open --
   -------------------

   function Evaluate_Open
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
      Mode : constant Integer := To_Integer (Arguments (2));
   begin
      if Mode not in 0 .. 2 then
         return To_Object (Leander.IO.No_Such_File);
      end if;
      return To_Object
        (Handle.IO.Open (Leander.IO.Open_Mode'Val (Mode)));
   end Evaluate_Open;

   ------------------------
   -- Evaluate_Path_Char --
   ------------------------

   function Evaluate_Path_Char
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
      Count : constant Integer := To_Integer (Arguments (2));
   begin
      Handle.IO.Add_Path_Character
        (To_Integer (Arguments (1)), Fresh => Count = 0);
      return To_Object (Count + 1);
   end Evaluate_Path_Char;

   --------------------------
   -- Evaluate_Read_Double --
   --------------------------

   pragma Validity_Checks (Off);
   --  A number out of range is an infinity.

   function Evaluate_Read_Double
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
      pragma Unreferenced (Handle, Arguments);
      use Leander.Doubles;
   begin
      return From_Double
        (Value (Ada.Strings.Unbounded.To_String (Number_Text)));
   end Evaluate_Read_Double;

   pragma Validity_Checks (On);

   --------------------
   -- Evaluate_Trace --
   --------------------

   function Evaluate_Trace
     (Handle : Leander.Handles.Reference;
      Arguments : Object_Array)
      return Object
   is
   begin
      Ada.Text_IO.Put_Line ("trace: " &  Handle.Debug_Image (Arguments (1)));
      return Arguments (1);
   end Evaluate_Trace;

   ---------------------
   -- Load_Primitives --
   ---------------------

   procedure Load_Primitives
     (Handle : Skit.Handles.Handle)
   is
      procedure Bind
        (Name : String;
         Value : Skit.Terms.Term);

      procedure Exec (Expr : String);

      function Resolve
        (Name : String)
         return Skit.Object;

      ----------
      -- Bind --
      ----------

      procedure Bind
        (Name : String;
         Value : Skit.Terms.Term)
      is
      begin
         Handle.Bind
           (Name => Name,
            Value =>
              Handle.Install
                (Skit.Compiler.Compile (Value),
                 Resolve'Access));
      end Bind;

      ----------
      -- Exec --
      ----------

      procedure Exec (Expr : String) is
         Unused : constant Skit.Terms.Term :=
           Skit.Parser.Parse (Expr, Bind'Access);
      begin
         pragma Unreferenced (Unused);
      end Exec;

      -------------
      -- Resolve --
      -------------

      function Resolve
        (Name : String)
         return Skit.Object
      is
      begin
         return Handle.Lookup (Name);
      end Resolve;

   begin
      --  Y is the built-in knot-tying fixpoint combinator (see
      --  Skit.Machines.Eval_Combinator).  It shares the recursive value in
      --  one self-referential node, so recursion is O(1) per step; the old
      --  combinator definition S S I (C B (S I I)) rebuilt the fixpoint each
      --  unfold, making every recursive traversal quadratic.
      Bind ("Y", Skit.Terms.Combinator (Skit.Combinators.Y));
      Exec ("!#id \x.x");
      Exec ("!#false \x.\y.y");
      Exec ("!#true \x.\y.x");
      Exec ("!#cons B* (B K) C (C I)");

      Handle.Bind ("#choose",
                   Handle.Primitive
                     (Evaluator'
                        (3, [Strict, Lazy, Lazy],
                         Evaluate_Choose'Access)));

      Handle.Bind ("#seq",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Lazy],
                         Evaluate_Seq'Access)));

      Handle.Bind
        ("#equal?",
         Handle.Primitive
           (Evaluator'(2, [Strict, Strict], Evaluate_Equal'Access)));

      Exec ("!#eq \x.\y.#choose (#equal? x y) #false #true");
      Handle.Bind ("#leq?",
                   Handle.Primitive (Integer_Evaluator'(Fn => Leq)));
      Exec ("!#le \x.\y.#choose (#leq? x y) #false #true");

      Handle.Bind ("#add",
                   Handle.Primitive (Integer_Evaluator'(Fn => Add)));
      Handle.Bind ("#sub",
                   Handle.Primitive (Integer_Evaluator'(Fn => Sub)));
      Handle.Bind ("#mul",
                   Handle.Primitive (Integer_Evaluator'(Fn => Mul)));
      Handle.Bind ("#div",
                   Handle.Primitive (Integer_Evaluator'(Fn => Divide)));
      Handle.Bind ("#mod",
                   Handle.Primitive (Integer_Evaluator'(Fn => Modulus)));

      Handle.Bind ("#bitAnd",
                   Handle.Primitive (Integer_Evaluator'(Fn => Bit_And)));
      Handle.Bind ("#bitOr",
                   Handle.Primitive (Integer_Evaluator'(Fn => Bit_Or)));
      Handle.Bind ("#bitXor",
                   Handle.Primitive (Integer_Evaluator'(Fn => Bit_Xor)));
      Handle.Bind ("#shiftL",
                   Handle.Primitive (Integer_Evaluator'(Fn => Shift_Left)));
      Handle.Bind ("#shiftR",
                   Handle.Primitive (Integer_Evaluator'(Fn => Shift_Right)));

      Handle.Bind ("#doubleAdd",
                   Handle.Primitive (Double_Evaluator'(Fn => Add)));
      Handle.Bind ("#doubleSub",
                   Handle.Primitive (Double_Evaluator'(Fn => Sub)));
      Handle.Bind ("#doubleMul",
                   Handle.Primitive (Double_Evaluator'(Fn => Mul)));
      Handle.Bind ("#doubleDiv",
                   Handle.Primitive (Double_Evaluator'(Fn => Divide)));
      Handle.Bind ("#doubleNegate",
                   Handle.Primitive (Double_Evaluator'(Fn => Negate)));
      Handle.Bind ("#intToDouble",
                   Handle.Primitive (Double_Evaluator'(Fn => From_Int)));
      Handle.Bind ("#doubleToInt",
                   Handle.Primitive (Double_Evaluator'(Fn => Truncate)));
      Handle.Bind ("#doubleWhole",
                   Handle.Primitive (Double_Evaluator'(Fn => Whole)));
      Handle.Bind ("#doublePower",
                   Handle.Primitive (Double_Evaluator'(Fn => Power)));
      Handle.Bind ("#doubleAtan2",
                   Handle.Primitive (Double_Evaluator'(Fn => Arc_Tangent)));
      Handle.Bind ("#doubleScale",
                   Handle.Primitive (Double_Evaluator'(Fn => Scale)));
      Handle.Bind ("#doubleExponent",
                   Handle.Primitive (Double_Evaluator'(Fn => Exponent)));
      --  #doubleExp, #doubleLog, #doubleSqrt ...
      for Fn in Leander.Doubles.Elementary_Function loop
         declare
            Name : constant String :=
                     Ada.Characters.Handling.To_Lower (Fn'Image);
         begin
            Handle.Bind
              ("#double"
               & Ada.Characters.Handling.To_Upper (Name (Name'First))
               & Name (Name'First + 1 .. Name'Last),
               Handle.Primitive (Elementary_Evaluator'(Fn => Fn)));
         end;
      end loop;
      Handle.Bind ("#doubleChar",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Strict],
                         Evaluate_Number_Char'Access)));
      Handle.Bind ("#doubleRead",
                   Handle.Primitive
                     (Evaluator'
                        (1, [1 => Strict],
                         Evaluate_Read_Double'Access)));
      Handle.Bind ("#doubleDigits",
                   To_Object (Leander.Doubles.Mantissa_Digits));
      Handle.Bind ("#doubleMinExponent",
                   To_Object (Leander.Doubles.Min_Exponent));
      Handle.Bind ("#doubleMaxExponent",
                   To_Object (Leander.Doubles.Max_Exponent));
      Handle.Bind ("#doubleShow",
                   Handle.Primitive
                     (Show_Double_Evaluator'(Machine => Handle)));

      --  Not #eq, which compares words: a NaN is not equal to itself, and
      --  0.0 equals -0.0.
      Handle.Bind ("#doubleEqual?",
                   Handle.Primitive (Double_Evaluator'(Fn => Equal)));
      Exec ("!#doubleEq \x.\y.#choose (#doubleEqual? x y) #false #true");
      Handle.Bind ("#doubleLeq?",
                   Handle.Primitive (Double_Evaluator'(Fn => Leq)));
      Exec ("!#doubleLe \x.\y.#choose (#doubleLeq? x y) #false #true");

      Handle.Bind ("#putChar",
                   Handle.Primitive
                     (Evaluator'
                        (3, [Strict, Strict, Strict],
                         Evaluate_Putchar'Access)));

      Handle.Bind ("#getChar",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Strict],
                         Evaluate_Getchar'Access)));

      Handle.Bind ("#pathChar",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Strict],
                         Evaluate_Path_Char'Access)));

      Handle.Bind ("#openFile",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Strict],
                         Evaluate_Open'Access)));

      Handle.Bind ("#closeFile",
                   Handle.Primitive
                     (Evaluator'
                        (2, [Strict, Strict],
                         Evaluate_Close'Access)));

      Handle.Bind ("#trace",
                   Handle.Primitive
                     (Evaluator'
                        (1, [Strict],
                         Evaluate_Trace'Access)));

      Handle.Bind ("#maxInt", To_Object (Max_Integer));
      Handle.Bind ("#minInt", To_Object (Min_Integer));

   end Load_Primitives;

end Leander.Primitives;
