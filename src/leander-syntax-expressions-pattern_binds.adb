with Leander.Data_Types;
with Leander.Names;
with Leander.Syntax.Bindings;
with Leander.Syntax.Records;

package body Leander.Syntax.Expressions.Pattern_Binds is

   function Can_Fail
     (Pattern : Leander.Syntax.Patterns.Reference;
      Env     : Leander.Environment.Reference)
      return Boolean;
   --  Whether a value of Pattern's type might not match it.  A variable
   --  or wildcard always matches, and a constructor does when its type
   --  has no other constructor and each of its arguments always matches.
   --  A literal, or a constructor whose type is not known, might not.

   --------------
   -- Can_Fail --
   --------------

   function Can_Fail
     (Pattern : Leander.Syntax.Patterns.Reference;
      Env     : Leander.Environment.Reference)
      return Boolean
   is
      use type Leander.Data_Types.Reference;
   begin
      if Pattern.Is_Variable then
         return False;
      elsif Pattern.Is_As then
         return Can_Fail (Pattern.As_Inner, Env);
      elsif Pattern.Is_Constructor then
         declare
            DT : constant Leander.Data_Types.Reference :=
                   Leander.Syntax.Records.Constructor_Type
                     (Env, Pattern.Constructor_Name);
         begin
            return DT = null
              or else DT.Constructor_Count /= 1
              or else (for some Arg of Pattern.Constructor_Args =>
                         Can_Fail (Arg, Env));
         end;
      else
         return True;
      end if;
   end Can_Fail;

   -------------
   -- To_Core --
   -------------

   overriding function To_Core
     (This : Instance)
      return Leander.Core.Expressions.Reference
   is
      Loc : constant Leander.Source.Source_Location := This.Location;
      --  A fresh name: a do block with two pattern binds nests two of
      --  these.
      Ok  : constant String :=
              Leander.Names.To_String (Leander.Names.New_Name);
      Bs  : constant Leander.Syntax.Bindings.Reference :=
              Leander.Syntax.Bindings.Empty (Monomorphic => True);
   begin
      Bs.Add_Binding (Loc, Ok, [This.Pattern], This.Rest);
      if Can_Fail (This.Pattern, This.Env) then
         Bs.Add_Binding
           (Loc, Ok, [Leander.Syntax.Patterns.Wildcard (Loc)],
            Application
              (Loc, This.Fail,
               String_Literal
                 (Loc,
                  Leander.Source.Show (Loc)
                  & ": Pattern match failure in do expression")));
      end if;

      return Let
        (Loc, Bs,
         Application
           (Loc,
            Application (Loc, This.Bind, This.Value),
            Variable (Loc, Ok))).To_Core;
   end To_Core;

end Leander.Syntax.Expressions.Pattern_Binds;
