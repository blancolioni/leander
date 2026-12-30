with Ada.Strings.Fixed;

package body Leander.Export_Wrappers is

   use Leander.Calculus;
   use Leander.Core.Types;

   function Name_Of (T : Reference) return String
   is (Leander.Core.To_String (T.Constructor.Id));

   function Is_Function (T : Reference) return Boolean
   is (T.Is_Application
       and then T.Left.Is_Application
       and then T.Left.Left.Is_Constructor
       and then Name_Of (T.Left.Left) = "(->)");

   function Is_Action (T : Reference) return Boolean
   is (T.Is_Application
       and then T.Left.Is_Constructor
       and then Name_Of (T.Left) = "IO");

   function Img (N : Natural) return String
   is (Ada.Strings.Fixed.Trim (N'Image, Ada.Strings.Left));

   function Var (Name : String) return Tree renames Symbol;

   function Seq (First, Second : Tree) return Tree
   is (Apply (Apply (Symbol ("#seq"), First), Second));
   --  Second, once First is evaluated.

   function Forcer (T : Reference) return Tree;
   --  A closed function that forces a value of type T and returns it.
   --  Each forcer binds names of its own, so one nested in another
   --  captures nothing.

   ------------
   -- Forcer --
   ------------

   function Forcer (T : Reference) return Tree is
   begin
      if T.Is_Constructor then
         --  Int, Double, Char, Bool, (): evaluated is wholly evaluated.
         return Lambda ("%v", Seq (Var ("%v"), Var ("%v")));

      elsif T.Left.Is_Constructor and then Name_Of (T.Left) = "[]" then
         --  [] = \a b. a and (:) x y = \a b. b x y, so xs applied to
         --  itself and a function of the head and tail is xs when empty.
         return Apply
           (Symbol ("Y"),
            Lambda
              ("%go",
               Lambda
                 ("%xs",
                  Apply
                    (Apply (Var ("%xs"), Var ("%xs")),
                     Lambda
                       ("%y",
                        Lambda
                          ("%ys",
                           Seq (Apply (Forcer (T.Right), Var ("%y")),
                                Seq (Apply (Var ("%go"), Var ("%ys")),
                                     Var ("%xs")))))))));

      else
         --  A tuple, with one constructor: t applied to a function of
         --  its fields.
         declare
            Count  : Natural := 0;
            Cursor : Reference := T;
         begin
            while Cursor.Is_Application loop
               Count := Count + 1;
               Cursor := Cursor.Left;
            end loop;

            declare
               Fields    : Type_Array (1 .. Count) := [others => T];
               Body_Tree : Tree := Var ("%t");
            begin
               Cursor := T;
               for I in reverse Fields'Range loop
                  Fields (I) := Cursor.Right;
                  Cursor := Cursor.Left;
               end loop;

               for I in reverse Fields'Range loop
                  Body_Tree :=
                    Seq (Apply (Forcer (Fields (I)), Var ("%a" & Img (I))),
                         Body_Tree);
               end loop;
               for I in reverse Fields'Range loop
                  Body_Tree := Lambda ("%a" & Img (I), Body_Tree);
               end loop;
               return Lambda ("%t", Apply (Var ("%t"), Body_Tree));
            end;
         end;
      end if;
   end Forcer;

   -------------
   -- Wrapper --
   -------------

   function Wrapper
     (Signature : Leander.Core.Types.Reference;
      Run_IO    : String)
      return Leander.Calculus.Tree
   is
      Count  : Natural := 0;
      Result : Reference := Signature;
   begin
      while Is_Function (Result) loop
         Count := Count + 1;
         Result := Result.Right;
      end loop;

      declare
         Call : Tree := Var ("%f");
      begin
         for I in 1 .. Count loop
            Call := Apply (Call, Var ("%x" & Img (I)));
         end loop;

         if Is_Action (Result) then
            Call := Apply (Symbol (Run_IO), Call);
            Result := Result.Right;
         end if;

         Call := Apply (Forcer (Result), Call);
         for I in reverse 1 .. Count loop
            Call := Lambda ("%x" & Img (I), Call);
         end loop;
         return Lambda ("%f", Call);
      end;
   end Wrapper;

end Leander.Export_Wrappers;
