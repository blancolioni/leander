with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Strings.Fixed;
with Ada.Unchecked_Conversion;
with Interfaces;

package body Leander.Doubles is

   pragma Validity_Checks (Off);  --  as in the spec

   function From_Bits is
     new Ada.Unchecked_Conversion (Interfaces.Unsigned_64, Long_Float);

   Infinity : constant Long_Float := From_Bits (16#7FF0_0000_0000_0000#);

   Wide_Word : constant Boolean := Integer'(Skit.Word_Size) = 64;

   Mantissa_Digits : constant Positive := (if Wide_Word then 53 else 22);
   --  Binary digits in a float's mantissa.

   Min_Exponent : constant Integer := (if Wide_Word then -1074 else -147);
   --  Every float is a multiple of 2 ** Min_Exponent. A single's is -149,
   --  and the word drops two bits.

   Limit : constant Long_Float := 2.0 ** 128;
   --  In the 32-bit word, a float this large is an infinity.

   function Is_Finite (X : Long_Float) return Boolean
   is (X'Valid);

   function Is_Negative (X : Long_Float) return Boolean
   is (Long_Float'Copy_Sign (1.0, X) < 0.0);
   --  True of -0.0 too.

   function Unit_Exponent (X : Long_Float) return Integer
   is (Integer'Max
         (Long_Float'Exponent (X) - Mantissa_Digits, Min_Exponent));
   --  The exponent of the last binary digit of X, which is not zero.

   procedure To_Digits
     (X        : Long_Float;
      Digit    : out String;
      Last     : out Natural;
      Exponent : out Integer)
     with Pre => X > 0.0 and then Is_Finite (X) and then Digit'First = 1;
   --  The fewest decimal digits, Digit (1 .. Last), for which
   --  0.d1d2... * 10 ** Exponent is nearer X than any other float.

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
                 F = 2 ** (Mantissa_Digits - 1) and then E > Min_Exponent;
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

   ----------------
   -- Whole_Part --
   ----------------

   function Whole_Part (X : Long_Float) return Long_Float is
   begin
      return (if Is_Finite (X) then Long_Float'Truncation (X) else X);
   end Whole_Part;

end Leander.Doubles;
