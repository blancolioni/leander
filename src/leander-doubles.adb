with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Strings.Fixed;
with Ada.Unchecked_Conversion;
with Interfaces.C;

package body Leander.Doubles is

   pragma Validity_Checks (Off);  --  as in the spec

   function From_Bits is
     new Ada.Unchecked_Conversion (Interfaces.Unsigned_64, Long_Float);

   Infinity : constant Long_Float := From_Bits (16#7FF0_0000_0000_0000#);

   Wide_Word : constant Boolean := Integer'(Skit.Word_Size) = 64;

   Last_Place : constant Integer := (if Wide_Word then -1074 else -147);
   --  Every float is a multiple of 2 ** Last_Place. A single's is -149,
   --  and the word drops two bits.

   Limit : constant Long_Float := 2.0 ** 128;
   --  In the 32-bit word, a float this large is an infinity.

   function Is_Finite (X : Long_Float) return Boolean
   is (X'Valid);

   function Is_Negative (X : Long_Float) return Boolean
   is (Long_Float'Copy_Sign (1.0, X) < 0.0);
   --  True of -0.0 too.

   function Mantissa_Digits return Positive
   is (if Wide_Word then 53 else 22);

   function Max_Exponent return Integer
   is (if Wide_Word then 1024 else 128);

   function Min_Exponent return Integer
   is (if Wide_Word then -1021 else -125);

   --  The C library's functions follow IEEE for infinities, NaNs and what
   --  is outside their domains, where Ada's raise.

   pragma Linker_Options ("-lm");

   function C_Exp (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "exp";
   function C_Log (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "log";
   function C_Sqrt (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "sqrt";
   function C_Sin (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "sin";
   function C_Cos (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "cos";
   function C_Tan (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "tan";
   function C_Asin (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "asin";
   function C_Acos (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "acos";
   function C_Atan (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "atan";
   function C_Sinh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "sinh";
   function C_Cosh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "cosh";
   function C_Tanh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "tanh";
   function C_Asinh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "asinh";
   function C_Acosh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "acosh";
   function C_Atanh (X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "atanh";
   function C_Pow (X, Y : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "pow";
   function C_Atan2 (Y, X : Long_Float) return Long_Float
     with Import, Convention => C, External_Name => "atan2";
   function C_Scalbn
     (X  : Long_Float;
      By : Interfaces.C.int)
      return Long_Float
     with Import, Convention => C, External_Name => "scalbn";

   function Unit_Exponent (X : Long_Float) return Integer
   is (Integer'Max
         (Long_Float'Exponent (X) - Mantissa_Digits, Last_Place));
   --  The exponent of the last binary digit of X, which is not zero.

   procedure To_Digits
     (X        : Long_Float;
      Digit    : out String;
      Last     : out Natural;
      Exponent : out Integer)
     with Pre => X > 0.0 and then Is_Finite (X) and then Digit'First = 1;
   --  The fewest decimal digits, Digit (1 .. Last), for which
   --  0.d1d2... * 10 ** Exponent is nearer X than any other float.

   -----------
   -- Apply --
   -----------

   function Apply
     (Fn : Elementary_Function;
      X  : Long_Float)
      return Long_Float
   is
   begin
      return (case Fn is
                 when Exp   => C_Exp (X),
                 when Log   => C_Log (X),
                 when Sqrt  => C_Sqrt (X),
                 when Sin   => C_Sin (X),
                 when Cos   => C_Cos (X),
                 when Tan   => C_Tan (X),
                 when Asin  => C_Asin (X),
                 when Acos  => C_Acos (X),
                 when Atan  => C_Atan (X),
                 when Sinh  => C_Sinh (X),
                 when Cosh  => C_Cosh (X),
                 when Tanh  => C_Tanh (X),
                 when Asinh => C_Asinh (X),
                 when Acosh => C_Acosh (X),
                 when Atanh => C_Atanh (X));
   end Apply;

   -----------------
   -- Arc_Tangent --
   -----------------

   function Arc_Tangent (Y, X : Long_Float) return Long_Float is
   begin
      return C_Atan2 (Y, X);
   end Arc_Tangent;

   --------------
   -- Exponent --
   --------------

   function Exponent (X : Long_Float) return Integer is
   begin
      return (if not Is_Finite (X) then Max_Exponent + 1
              elsif X = 0.0 then 0
              else Long_Float'Exponent (X));
   end Exponent;

   -----------------
   -- From_Double --
   -----------------

   function From_Double (X : Long_Float) return Skit.Object is
      Value : Long_Float := X;
   begin
      if not Wide_Word and then X /= 0.0 and then Is_Finite (X) then
         declare
            E : constant Integer := Unit_Exponent (X);
         begin
            Value :=
              Long_Float'Copy_Sign
                (Long_Float'Scaling
                   (Long_Float'Unbiased_Rounding
                      (Long_Float'Scaling (X, -E)), E),
                 X);
            if abs Value >= Limit then
               Value := Long_Float'Copy_Sign (Infinity, X);
            end if;
         end;
      end if;

      --  The 32-bit word holds a Float, and To_Object (Float) takes an
      --  infinity too.
      return (if Wide_Word
              then Skit.To_Object (Value)
              else Skit.To_Object (Float (Value)));
   end From_Double;

   -----------
   -- Power --
   -----------

   function Power (X, Y : Long_Float) return Long_Float is
   begin
      return C_Pow (X, Y);
   end Power;

   -----------
   -- Scale --
   -----------

   function Scale (X : Long_Float; By : Integer) return Long_Float is
   begin
      return C_Scalbn (X, Interfaces.C.int (By));
   end Scale;

   ----------
   -- Show --
   ----------

   function Show (X : Long_Float) return String is
      use Ada.Strings.Fixed;
      Digit    : String (1 .. 20);
      Last     : Natural;
      Exponent : Integer;
   begin
      if X /= X then
         return "NaN";
      elsif Is_Negative (X) then
         return "-" & Show (-X);
      elsif not Is_Finite (X) then
         return "Infinity";
      elsif X = 0.0 then
         return "0.0";
      end if;

      To_Digits (X, Digit, Last, Exponent);

      if Exponent not in 0 .. 7 then
         return Digit (1) & "."
           & (if Last = 1 then "0" else Digit (2 .. Last))
           & "e" & (if Exponent - 1 < 0 then "-" else "")
           & Trim (Integer'Image (abs (Exponent - 1)), Ada.Strings.Left);
      elsif Exponent = 0 then
         return "0." & Digit (1 .. Last);
      elsif Last <= Exponent then
         return Digit (1 .. Last) & (Exponent - Last) * '0' & ".0";
      else
         return Digit (1 .. Exponent) & "." & Digit (Exponent + 1 .. Last);
      end if;
   end Show;

   ----------
   -- Show --
   ----------

   function Show (X : Skit.Object) return String is
   begin
      return Show (To_Double (X));
   end Show;

   ---------------
   -- To_Digits --
   ---------------

   --  floatToDigits, from the Report's Numeric module (after Burger and
   --  Dybvig, "Printing Floating-Point Numbers Quickly and Accurately").
   --  X is R / S, and the numbers nearer to X than to its neighbours are
   --  those between (R - M_Down) / S and (R + M_Up) / S.

   procedure To_Digits
     (X        : Long_Float;
      Digit    : out String;
      Last     : out Natural;
      Exponent : out Integer)
   is
      use Ada.Numerics.Big_Numbers.Big_Integers;

      package Conversions is
        new Signed_Conversions (Long_Long_Integer);

      Two : constant Valid_Big_Integer := 2;
      Ten : constant Valid_Big_Integer := 10;

      E : constant Integer := Unit_Exponent (X);
      F : constant Long_Long_Integer :=
            Long_Long_Integer (Long_Float'Scaling (X, -E));
      --  X = F * 2 ** E

      Uneven : constant Boolean :=
                 F = 2 ** (Mantissa_Digits - 1) and then E > Last_Place;
      --  X is a power of two, so the float below it is half as far away
      --  as the one above.

      R      : Valid_Big_Integer :=
                 Conversions.To_Big_Integer (F)
                 * 2 ** (Integer'Max (E, 0) + (if Uneven then 2 else 1));
      S      : Valid_Big_Integer :=
                 Two ** (Integer'Max (-E, 0) + (if Uneven then 2 else 1));
      M_Down : Valid_Big_Integer := Two ** Integer'Max (E, 0);
      M_Up   : Valid_Big_Integer := (if Uneven then 2 * M_Down else M_Down);

      D         : Natural;
      Low, High : Boolean;
   begin
      --  The least Exponent with X + M_Up <= 10 ** Exponent. The binary
      --  exponent gives an estimate that is never too large.

      Exponent :=
        Integer (Long_Float'Floor
                 (Long_Float (Long_Float'Exponent (X) - 1)
                  * 0.301_029_995_663_981)) - 1;
      if Exponent >= 0 then
         S := S * Ten ** Exponent;
      else
         declare
            Scale : constant Valid_Big_Integer := Ten ** (-Exponent);
         begin
            R := R * Scale;
            M_Up := M_Up * Scale;
            M_Down := M_Down * Scale;
         end;
      end if;
      while R + M_Up > S loop
         S := S * Ten;
         Exponent := Exponent + 1;
      end loop;

      Digit := [others => '0'];
      Last := 0;
      loop
         R := R * Ten;
         M_Up := M_Up * Ten;
         M_Down := M_Down * Ten;
         D := To_Integer (R / S);
         R := R mod S;
         Low := R < M_Down;
         High := R + M_Up > S;
         if High and then (not Low or else R * Two >= S) then
            D := D + 1;
         end if;
         Last := Last + 1;
         Digit (Last) := Character'Val (Character'Pos ('0') + D);
         exit when Low or else High;
      end loop;
   end To_Digits;

   ---------------
   -- To_Double --
   ---------------

   function To_Double (X : Skit.Object) return Long_Float is
   begin
      if not Skit.Is_Float (X) then
         raise Constraint_Error with "expected a Double";
      end if;
      return Skit.To_Float (X);
   end To_Double;

   --------------
   -- Truncate --
   --------------

   function Truncate (X : Long_Float) return Integer is
      Modulus : constant := 2.0 ** 32;
      --  A multiple of an Int's range in either word.
   begin
      if not Is_Finite (X) then
         return 0;
      end if;

      declare
         Whole : constant Long_Long_Integer :=
                   Long_Long_Integer
                     (Long_Float'Remainder
                        (Long_Float'Truncation (X), Modulus));
         --  Exact, and within 2 ** 31 of zero.
         Low   : constant Long_Long_Integer := Skit.Min_Integer;
         Size  : constant Long_Long_Integer :=
                   Skit.Max_Integer - Skit.Min_Integer + 1;
      begin
         return Integer ((Whole - Low) mod Size + Low);
      end;
   end Truncate;

   -----------
   -- Value --
   -----------

   function Value (Image : String) return Long_Float is
      use Ada.Numerics.Big_Numbers.Big_Integers;

      package Conversions is
        new Signed_Conversions (Long_Long_Integer);

      Digit    : String (1 .. Image'Length);
      Last     : Natural := 0;
      --  The digits, from the first that is not zero.
      Tens     : Integer := 0;
      --  The number is Digit (1 .. Last), as an integer, * 10 ** Tens.
      Written  : Integer := 0;
      Fraction : Boolean := False;
      Position : Positive := Image'First;
   begin
      while Position <= Image'Last
        and then Image (Position) not in 'e' | 'E'
      loop
         if Image (Position) = '.' then
            Fraction := True;
         else
            if Last > 0 or else Image (Position) /= '0' then
               Last := Last + 1;
               Digit (Last) := Image (Position);
            end if;
            if Fraction then
               Tens := Tens - 1;
            end if;
         end if;
         Position := Position + 1;
      end loop;

      if Last = 0 then
         return 0.0;
      end if;

      --  An exponent too large for an Integer is far out of range either
      --  way, unless the digits are as many, so it stops growing.
      for Ch of Image (Position .. Image'Last) loop
         if Ch in '0' .. '9' and then Written < 10 ** 8 then
            Written :=
              Written * 10 + Character'Pos (Ch) - Character'Pos ('0');
         end if;
      end loop;
      Tens :=
        (if Position < Image'Last and then Image (Position + 1) = '-'
         then Tens - Written else Tens + Written);

      --  It is at least 10 ** (Last + Tens - 1), and less than ten times
      --  that. Either word's largest float is under 10 ** 309, and its
      --  smallest over 10 ** (-324).
      if Last + Tens > 310 then
         return Infinity;
      elsif Last + Tens < -330 then
         return 0.0;
      end if;

      declare
         Two       : constant Valid_Big_Integer := 2;
         Ten       : constant Valid_Big_Integer := 10;
         E         : Integer :=
                       Integer'Max
                         (Integer
                            (Long_Float'Floor
                               (Long_Float (Last + Tens - 1)
                                * 3.321_928_094_887_362))
                          - Mantissa_Digits,
                          Last_Place);
         --  The exponent of the last binary digit, or a little less.
         Top       : Valid_Big_Integer :=
                       From_String (Digit (1 .. Last))
                       * Ten ** Integer'Max (Tens, 0)
                       * Two ** Integer'Max (-E, 0);
         Bottom    : Valid_Big_Integer :=
                       Ten ** Integer'Max (-Tens, 0)
                       * Two ** Integer'Max (E, 0);
         Quotient  : Valid_Big_Integer := 0;
         Remainder : Valid_Big_Integer := 0;
      begin
         while Top >= Bottom * Two ** Mantissa_Digits loop
            Bottom := Bottom * Two;
            E := E + 1;
         end loop;

         --  To the nearest, and to an even one from halfway.
         Quotient := Top / Bottom;
         Remainder := Top - Quotient * Bottom;
         Top := Remainder * Two;
         if Top > Bottom
           or else (Top = Bottom and then Quotient mod Two = 1)
         then
            Quotient := Quotient + 1;
         end if;

         declare
            F : constant Long_Float :=
                  Long_Float (Conversions.From_Big_Integer (Quotient));
         begin
            return (if F /= 0.0
                      and then Long_Float'Exponent (F) + E > Max_Exponent
                    then Infinity
                    else Scale (F, E));
         end;
      end;
   end Value;

   ----------------
   -- Whole_Part --
   ----------------

   function Whole_Part (X : Long_Float) return Long_Float is
   begin
      return (if Is_Finite (X) then Long_Float'Truncation (X) else X);
   end Whole_Part;

end Leander.Doubles;
