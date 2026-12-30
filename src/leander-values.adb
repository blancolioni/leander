with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;

with Leander.Doubles;

package body Leander.Values is

   pragma Validity_Checks (Off);
   --  An infinity or a NaN is invalid data to -gnatVa.

   type Node (Kind : Value_Kind; Count : Natural) is
      record
         References : Natural := 1;
         case Kind is
            when Unit_Kind =>
               null;
            when Integer_Kind =>
               Integer_Value : Integer;
            when Double_Kind =>
               Double_Value : Long_Float;
            when Boolean_Kind =>
               Boolean_Value : Boolean;
            when Character_Kind =>
               Character_Value : Character;
            when List_Kind | Tuple_Kind =>
               Items : Value_Array (1 .. Count);
         end case;
      end record;
   --  Shared by every copy of a value, and freed with the last.

   procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Access);

   function Make (N : Node_Access) return Value
   is (Ada.Finalization.Controlled with Node => N);

   ------------
   -- Adjust --
   ------------

   overriding procedure Adjust (This : in out Value) is
   begin
      if This.Node /= null then
         This.Node.References := This.Node.References + 1;
      end if;
   end Adjust;

   -------------
   -- Element --
   -------------

   function Element (Item : Value; Index : Positive) return Value
   is (Item.Node.Items (Index));

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (This : in out Value) is
      N : Node_Access := This.Node;
   begin
      This.Node := null;
      if N /= null then
         N.References := N.References - 1;
         if N.References = 0 then
            Free (N);
         end if;
      end if;
   end Finalize;

   -----------
   -- Image --
   -----------

   function Image (Item : Value) return String is
      use Ada.Strings.Unbounded;

      function Img (N : Integer) return String
      is (Ada.Strings.Fixed.Trim (N'Image, Ada.Strings.Left));

      Result : Unbounded_String;
   begin
      case Kind (Item) is
         when Unit_Kind =>
            return "()";
         when Integer_Kind =>
            return Img (To_Integer (Item));
         when Double_Kind =>
            return Leander.Doubles.Show
              (Leander.Doubles.From_Double (To_Double (Item)));
         when Boolean_Kind =>
            return (if To_Boolean (Item) then "True" else "False");
         when Character_Kind =>
            return "'" & To_Character (Item) & "'";
         when List_Kind | Tuple_Kind =>
            if Kind (Item) = List_Kind
              and then Length (Item) > 0
              and then Is_String (Item)
            then
               return '"' & To_String (Item) & '"';
            end if;
            for I in 1 .. Length (Item) loop
               if I > 1 then
                  Append (Result, ",");
               end if;
               Append (Result, Image (Element (Item, I)));
            end loop;
            return (if Kind (Item) = List_Kind
                    then "[" & To_String (Result) & "]"
                    else "(" & To_String (Result) & ")");
      end case;
   end Image;

   ----------
   -- Kind --
   ----------

   function Kind (Item : Value) return Value_Kind
   is (Item.Node.Kind);

   ------------
   -- Length --
   ------------

   function Length (Item : Value) return Natural
   is (Item.Node.Count);

   ----------
   -- List --
   ----------

   function List (Items : Value_Array) return Value is
   begin
      return Make
        (new Node'(Kind       => List_Kind,
                   Count      => Items'Length,
                   References => 1,
                   Items      => Items));
   end List;

   ------------------
   -- To_Boolean --
   ------------------

   function To_Boolean (Item : Value) return Boolean
   is (Item.Node.Boolean_Value);

   ------------------
   -- To_Character --
   ------------------

   function To_Character (Item : Value) return Character
   is (Item.Node.Character_Value);

   ---------------
   -- To_Double --
   ---------------

   function To_Double (Item : Value) return Long_Float
   is (Item.Node.Double_Value);

   ----------------
   -- To_Integer --
   ----------------

   function To_Integer (Item : Value) return Integer
   is (Item.Node.Integer_Value);

   ---------------
   -- To_String --
   ---------------

   function To_String (Item : Value) return String is
   begin
      return Result : String (1 .. Length (Item)) do
         for I in Result'Range loop
            Result (I) := To_Character (Element (Item, I));
         end loop;
      end return;
   end To_String;

   --------------
   -- To_Value --
   --------------

   function To_Value (Item : Integer) return Value
   is (Make (new Node'(Kind          => Integer_Kind,
                       Count         => 0,
                       References    => 1,
                       Integer_Value => Item)));

   function To_Value (Item : Long_Float) return Value
   is (Make (new Node'(Kind         => Double_Kind,
                       Count        => 0,
                       References   => 1,
                       Double_Value => Item)));

   function To_Value (Item : Boolean) return Value
   is (Make (new Node'(Kind          => Boolean_Kind,
                       Count         => 0,
                       References    => 1,
                       Boolean_Value => Item)));

   function To_Value (Item : Character) return Value
   is (Make (new Node'(Kind            => Character_Kind,
                       Count           => 0,
                       References      => 1,
                       Character_Value => Item)));

   function To_Value (Item : String) return Value is
      Items : Value_Array (1 .. Item'Length);
   begin
      for I in Items'Range loop
         Items (I) := To_Value (Item (Item'First + I - 1));
      end loop;
      return List (Items);
   end To_Value;

   -----------
   -- Tuple --
   -----------

   function Tuple (Items : Value_Array) return Value is
   begin
      return Make
        (new Node'(Kind       => Tuple_Kind,
                   Count      => Items'Length,
                   References => 1,
                   Items      => Items));
   end Tuple;

   ----------
   -- Unit --
   ----------

   function Unit return Value
   is (Make (new Node'(Kind => Unit_Kind, Count => 0, References => 1)));

end Leander.Values;
