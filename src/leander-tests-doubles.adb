with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Conversion;

with Interfaces;

with Leander.Doubles;

with Skit.Handles.Images;

package body Leander.Tests.Doubles is

   pragma Validity_Checks (Off);
   --  An infinity or a NaN is invalid data to -gnatVa.

   use type Skit.Object;

   Wide_Word : constant Boolean := Integer'(Skit.Word_Size) = 64;

   function Held (X : Long_Float) return Long_Float
   is (Leander.Doubles.To_Double (Leander.Doubles.From_Double (X)));
   --  X as the word holds it.

   procedure Test_Show
     (X      : Long_Float;
      Wide   : String;
      Narrow : String);
   --  X, held in a word, is shown as Wide in the 64-bit word and as
   --  Narrow in the 32-bit one.

   procedure Test_Value;
   --  Value is the nearest Double, and reads back what Show writes.

   procedure Test_Images;
   --  A module image holds every kind of Double.

   ---------------
   -- Run_Tests --
   ---------------

   procedure Run_Tests is
      use Leander.Doubles;
      Past_Max : constant Long_Float := Long_Float (Skit.Max_Integer) + 1.0;
   begin
      Test_Show (0.1, "0.1", "0.1");
      Test_Show (0.1 + Held (0.2), "0.30000000000000004", "0.3");
      Test_Show (1.0 / 3.0, "0.3333333333333333", "0.3333334");
      Test_Show (2.0 / 3.0, "0.6666666666666666", "0.6666667");
      Test_Show (123_456.789, "123456.789", "123456.78");
      Test_Show (9_999_999.0, "9999999.0", "1.0e7");

      --  Powers of two, whose neighbours are not evenly spaced, and
      --  1.0e23, which is halfway between two doubles.
      Test_Show (2.0 ** (-44), "5.684341886080802e-14", "5.684342e-14");
      Test_Show (2.0 ** 100, "1.2676506002282294e30", "1.2676506e30");
      Test_Show (1.0e23, "9.999999999999999e22", "1.0e23");

      --  The ends of the range.
      Test_Show (Long_Float'Last, "1.7976931348623157e308", "Infinity");
      Test_Show (Long_Float'First, "-1.7976931348623157e308", "-Infinity");
      Test_Show (2.0 ** (-1074), "5.0e-324", "0.0");
      Test_Show (2.0 ** (-1022), "2.2250738585072014e-308", "0.0");

      --  An Int out of range wraps.
      Test ("Double: truncate past maxBound",
            Truncate (Past_Max) = Skit.Min_Integer);
      Test ("Double: truncate past minBound",
            Truncate (-Past_Max - 1.0) = Skit.Max_Integer);
      Test ("Double: truncate 2 ** 40 + 5.5",
            Truncate (2.0 ** 40 + 5.5) = 5);
      Test ("Double: truncate 2 ** 1000", Truncate (2.0 ** 1000) = 0);

      declare
         Caught : Boolean := False;
      begin
         begin
            Caught := To_Double (Skit.To_Object (Integer'(1))) < 0.0;
         exception
            when Constraint_Error =>
               Caught := True;
         end;
         Test ("Double: an Int is not taken for a Double", Caught);
      end;

      Test_Value;
      Test_Images;
   exception
      when E : others =>
         Error ("Double", Ada.Exceptions.Exception_Message (E));
   end Run_Tests;

   -----------------
   -- Test_Images --
   -----------------

   procedure Test_Images is
      use Ada.Strings.Unbounded;

      Path : constant String := "test_doubles.skix";
      Zero : constant Long_Float := Held (0.0);
      --  Not static, so that dividing by it is left to run time.

      type Long_Float_Array is array (Positive range <>) of Long_Float;

      Values : constant Long_Float_Array :=
                 [0.1, -0.0, Long_Float'Last, 2.0 ** (-1074),
                  Long_Float (Float'Last), 2.0 ** (-140),
                  1.0 / Zero, -1.0 / Zero, Zero / Zero];

      function Name (Index : Positive) return String
      is ([Character'Val (Character'Pos ('a') + Index)]);

      Hw : constant Skit.Handles.Handle :=
             Skit.Handles.New_Handle (Core_Size => 1024);
      Hr : constant Skit.Handles.Handle :=
             Skit.Handles.New_Handle (Core_Size => 1024);
   begin
      for I in Values'Range loop
         Hw.Bind (Name (I), Leander.Doubles.From_Double (Values (I)));
      end loop;
      Skit.Handles.Images.Write
        (Hw, Path, [for I in Values'Range => To_Unbounded_String (Name (I))]);
      Skit.Handles.Images.Read (Hr, Path);
      Ada.Directories.Delete_File (Path);

      for I in Values'Range loop
         declare
            Written : constant Skit.Object := Hw.Lookup (Name (I));
         begin
            Test ("Double: in an image: "
                  & Leander.Doubles.Show
                      (Leander.Doubles.To_Double (Written)),
                  Skit.Is_Float (Written)
                  and then Hr.Lookup (Name (I)) = Written);
         end;
      end loop;
   end Test_Images;

   ---------------
   -- Test_Show --
   ---------------

   procedure Test_Show
     (X      : Long_Float;
      Wide   : String;
      Narrow : String)
   is
      Expected : constant String := (if Wide_Word then Wide else Narrow);
   begin
      Test ("Double: show " & Expected,
            Expected, Leander.Doubles.Show (Held (X)));
   end Test_Show;

   ----------------
   -- Test_Value --
   ----------------

   procedure Test_Value is
      use type Interfaces.Unsigned_64;

      function To_Double is
        new Ada.Unchecked_Conversion (Interfaces.Unsigned_64, Long_Float);

      procedure Check (Image, Wide, Narrow : String);
      --  The Value of Image is shown as Wide in the 64-bit word and as
      --  Narrow in the 32-bit one.

      -----------
      -- Check --
      -----------

      procedure Check (Image, Wide, Narrow : String) is
         X : constant Long_Float := Leander.Doubles.Value (Image);
      begin
         Test ("Double: value of " & Image,
               (if Wide_Word then Wide else Narrow),
               Leander.Doubles.Show (X));
         Test ("Double: the word holds the value of " & Image,
               X = Held (X));
      end Check;

      Bits  : Interfaces.Unsigned_64 := 16#9E37_79B9_7F4A_7C15#;
      Wrong : Natural := 0;
   begin
      Check ("0.1", "0.1", "0.1");
      Check ("000.0e5", "0.0", "0.0");
      Check ("1000", "1000.0", "1000.0");
      Check ("0.00123E+2", "0.123", "0.123");

      --  Halfway between 1 and the next double, to the even one, and a
      --  little over halfway. In the 32-bit word both are 1.
      Check ("1.00000000000000011102230246251565404236316680908203125",
             "1.0", "1.0");
      Check ("1.00000000000000011102230246251565404236316680908203126",
             "1.0000000000000002", "1.0");
      Check ("9007199254740993", "9.007199254740992e15", "9.0072e15");

      --  The ends of the range, and past them.
      Check ("1.7976931348623157e308", "1.7976931348623157e308",
             "Infinity");
      Check ("1.7976931348623159e308", "Infinity", "Infinity");
      Check ("3.5e38", "3.5e38", "Infinity");
      Check ("5e-324", "5.0e-324", "0.0");
      Check ("2.4e-324", "0.0", "0.0");
      Check ("1e99999999999", "Infinity", "Infinity");
      Check ("1e-99999999999", "0.0", "0.0");

      for I in 1 .. 2_000 loop
         Bits := Bits xor Interfaces.Shift_Left (Bits, 13);
         Bits := Bits xor Interfaces.Shift_Right (Bits, 7);
         Bits := Bits xor Interfaces.Shift_Left (Bits, 17);
         declare
            X : constant Long_Float :=
                  Held (abs (if I mod 2 = 0 or else not Wide_Word
                             then Long_Float (Bits mod 2 ** 40)
                                  * 2.0 ** (Integer (Bits mod 200) - 140)
                             else To_Double (Bits)));
         begin
            if X'Valid
              and then Leander.Doubles.Value (Leander.Doubles.Show (X)) /= X
            then
               Wrong := Wrong + 1;
            end if;
         end;
      end loop;
      Test ("Double: value of show", Wrong = 0);
   end Test_Value;

end Leander.Tests.Doubles;
