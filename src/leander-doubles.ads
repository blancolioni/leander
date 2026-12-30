with Skit;

package Leander.Doubles is

   --  Haskell's Double, as the machine holds it: an IEEE double in Skit's
   --  64-bit word, or in the 32-bit word a single with a 22-bit mantissa.
   --
   --  Arithmetic is IEEE arithmetic in both. Nothing raises: dividing by
   --  zero or overflowing gives an infinity, and 0/0 a NaN. A NaN is
   --  unequal to everything, itself included, and is not ordered.

   pragma Validity_Checks (Off);
   --  A NaN or an infinity is invalid data to -gnatVa.

   function From_Double (X : Long_Float) return Skit.Object;
   --  X rounded to the nearest float that the word holds. Skit's
   --  To_Object truncates in the 32-bit word, and has no value there for
   --  an X that is out of range, which is an infinity here.

   function To_Double (X : Skit.Object) return Long_Float;
   --  Raises Constraint_Error if X is not a float object.

   function Truncate (X : Long_Float) return Integer;
   --  X rounded towards zero, as an Int. One out of range wraps, as Int
   --  arithmetic does, and an infinity or a NaN is 0: what the Report's
   --  fromInteger (truncate X) comes to, where an Integer has no limit.

   function Whole_Part (X : Long_Float) return Long_Float;
   --  X rounded towards zero. An infinity or a NaN is itself.

   function Value (Image : String) return Long_Float;
   --  The Double nearest the number that Image writes, as the word holds
   --  it, or an infinity if that is out of range. Image is a Haskell
   --  decimal: digits, with or without a fraction and an exponent.

   type Elementary_Function is
     (Exp, Log, Sqrt,
      Sin, Cos, Tan, Asin, Acos, Atan,
      Sinh, Cosh, Tanh, Asinh, Acosh, Atanh);

   function Apply
     (Fn : Elementary_Function;
      X  : Long_Float)
      return Long_Float;
   --  Fn (X), as the C library has it: outside Fn's domain it is a NaN,
   --  and log 0 is an infinity. Not rounded to the word.

   function Power (X, Y : Long_Float) return Long_Float;
   function Arc_Tangent (Y, X : Long_Float) return Long_Float;
   --  X ** Y, and the angle of the point (X, Y), in every quadrant.

   function Scale (X : Long_Float; By : Integer) return Long_Float;
   --  X * 2 ** By.

   function Exponent (X : Long_Float) return Integer;
   --  The E for which X = M * 2 ** E, with 0.5 <= abs M < 1; 0 for a zero,
   --  and one past the largest for an infinity or a NaN.

   function Mantissa_Digits return Positive;
   --  The binary digits in a Double's mantissa.

   function Min_Exponent return Integer;
   function Max_Exponent return Integer;
   --  The range of Exponent (X), for an X that is finite and has all of
   --  its digits.

   function Show (X : Long_Float) return String;
   --  X as Haskell's show writes it: the fewest digits that tell X from
   --  its neighbours in the word, as 0.1, 1.0e-2 or 1.0e7. X is a value
   --  that the word holds.

   function Show (X : Skit.Object) return String;
   --  For a caller compiled with -gnatVa, which can't pass an infinity.

   pragma Validity_Checks (On);

end Leander.Doubles;
