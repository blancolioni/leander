with Leander.Core.Qualifiers;
with Leander.Core.Types;
with Leander.Doubles;

package body Leander.Core.Literals is

   function Float_Constant (Image : String) return Leander.Calculus.Tree;
   --  The Double that Image writes.

   function Make (Tag : Instance_Tag;
                  Image : String)
                  return Instance
   is (Tag, Ada.Strings.Unbounded.To_Unbounded_String (Image));

   -----------------------
   -- Character_Literal --
   -----------------------

   function Character_Literal
     (Code : Natural)
      return Instance
   is
   begin
      return Make (LChar, Code'Image);
   end Character_Literal;

   --------------------
   -- Float_Constant --
   --------------------

   pragma Validity_Checks (Off);
   --  Image can write a number too large for a Double, which is then an
   --  infinity, and so invalid data to -gnatVa.

   function Float_Constant (Image : String) return Leander.Calculus.Tree is
      use Leander.Calculus;

      Value : constant Long_Float :=
                Leander.Doubles.To_Double
                  (Leander.Doubles.From_Double (Long_Float'Value (Image)));
      --  Rounded to the machine's word, as arithmetic rounds: Skit
      --  truncates a constant that the word does not hold.
   begin
      if Value'Valid then
         return Number (Value);
      else
         --  An infinity has no constant, so work it out.
         return Apply
           (Apply (Symbol ("#doubleDiv"), Number (Long_Float'(1.0))),
            Number (Long_Float'(0.0)));
      end if;
   end Float_Constant;

   pragma Validity_Checks (On);

   -------------------
   -- Float_Literal --
   -------------------

   function Float_Literal
     (Image : String)
      return Instance
   is
   begin
      return Make (LFloat, Image);
   end Float_Literal;

   --------------
   -- Get_Type --
   --------------

   function Get_Type
     (This : Instance)
      return Leander.Core.Qualified_Types.Reference
   is
      use Leander.Core.Qualified_Types;
      use Leander.Core.Qualifiers;
   begin
      case This.Tag is
         when LChar =>
            return Qualified_Type (Empty, Types.T_Char);
         when LFloat =>
            return Qualified_Type (Empty, Types.T_Double);
         when LInteger =>
            return Qualified_Type (Empty, Types.T_Int);
         when LString =>
            return Qualified_Type (Empty, Types.T_String);
      end case;
   end Get_Type;

   ---------------------
   -- Integer_Literal --
   ---------------------

   function Integer_Literal
     (Image : String)
      return Instance
   is
   begin
      return Make (LInteger, Image);
   end Integer_Literal;

   --------------------
   -- String_Literal --
   --------------------

   function String_Literal
     (S : String)
      return Instance
   is
   begin
      return Make (LString, S);
   end String_Literal;

   -----------------
   -- To_Calculus --
   -----------------

   function To_Calculus
     (This : Instance)
      return Leander.Calculus.Tree
   is
      use Leander.Calculus;
      Image : constant String :=
                Ada.Strings.Unbounded.To_String (This.Image);
   begin
      case This.Tag is
         when LChar =>
            return Number (Integer'Value (Image));
         when LFloat =>
            return Float_Constant (Image);
         when LInteger =>
            return Number (Integer'Value (Image));
         when LString =>
            declare
               T : Tree := Symbol ("[]");
            begin
               for Ch of reverse Image loop
                  T :=
                    Apply
                      (Apply
                         (Symbol (":"),
                          Number (Character'Pos (Ch))),
                       T);
               end loop;
               return T;
            end;
      end case;
   end To_Calculus;

end Leander.Core.Literals;
