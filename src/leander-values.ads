private with Ada.Finalization;

package Leander.Values is

   --  The values a host exchanges with a foreign export (ADR 0004,
   --  section 1): Int, Double, Bool, Char, (), and lists and tuples of
   --  these. A String is a list of characters. A value is immutable, and
   --  copying one shares it.

   Argument_Error : exception;
   --  Raised by a call of a foreign export whose arguments are not values
   --  of its argument types (Leander.Calls).

   type Value_Kind is
     (Unit_Kind, Integer_Kind, Double_Kind, Boolean_Kind, Character_Kind,
      List_Kind, Tuple_Kind);

   type Value is private;

   type Value_Array is array (Positive range <>) of Value;

   function Unit return Value;
   function To_Value (Item : Integer) return Value;
   function To_Value (Item : Long_Float) return Value;
   --  A Double. The machine rounds it to its own word, which holds every
   --  Long_Float in NaN_Boxed_64, and fewer digits in Tagged_32.
   function To_Value (Item : Boolean) return Value;
   function To_Value (Item : Character) return Value;
   function To_Value (Item : String) return Value;
   --  A list of Item's characters.

   function List (Items : Value_Array) return Value;
   function Tuple (Items : Value_Array) return Value
     with Pre => Items'Length >= 2;

   function Kind (Item : Value) return Value_Kind;

   function To_Integer (Item : Value) return Integer
     with Pre => Kind (Item) = Integer_Kind;
   function To_Double (Item : Value) return Long_Float
     with Pre => Kind (Item) = Double_Kind;
   --  It may be an infinity or a NaN, as Haskell's arithmetic gives them.
   --  To GNAT's validity checks on floats (-gnatVf, which -gnatVa
   --  includes) those are invalid data, so a host compiled with them
   --  gets Constraint_Error for one unless it turns them off, with pragma
   --  Validity_Checks (Off), where it uses the result.
   function To_Boolean (Item : Value) return Boolean
     with Pre => Kind (Item) = Boolean_Kind;
   function To_Character (Item : Value) return Character
     with Pre => Kind (Item) = Character_Kind;

   function Length (Item : Value) return Natural
     with Pre => Kind (Item) in List_Kind | Tuple_Kind;
   --  The number of elements of a list, or fields of a tuple.

   function Element (Item : Value; Index : Positive) return Value
     with Pre => Kind (Item) in List_Kind | Tuple_Kind
                 and then Index <= Length (Item);

   function Is_String (Item : Value) return Boolean
   is (Kind (Item) = List_Kind
       and then (for all I in 1 .. Length (Item) =>
                   Kind (Element (Item, I)) = Character_Kind));
   --  An empty list is a string too.

   function To_String (Item : Value) return String
     with Pre => Is_String (Item);

   function Image (Item : Value) return String;
   --  As Haskell's show would write it: 1, 1.5, True, 'c', (), [1,2], (1,'c'),
   --  and a list of characters as "text".

private

   type Node (Kind : Value_Kind; Count : Natural);
   type Node_Access is access Node;

   type Value is new Ada.Finalization.Controlled with
      record
         Node : Node_Access;
      end record;

   overriding procedure Adjust (This : in out Value);
   overriding procedure Finalize (This : in out Value);

end Leander.Values;
