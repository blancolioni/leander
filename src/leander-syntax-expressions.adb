with Leander.Syntax.Expressions.Applications;
with Leander.Syntax.Expressions.As_Patterns;
with Leander.Syntax.Expressions.Constructors;
with Leander.Syntax.Expressions.Lambdas;
with Leander.Syntax.Expressions.Lets;
with Leander.Syntax.Expressions.Literals;
with Leander.Syntax.Expressions.Pattern_Binds;
with Leander.Syntax.Expressions.Records;
with Leander.Syntax.Expressions.Variables;

package body Leander.Syntax.Expressions is

   ----------------
   -- To_Pattern --
   ----------------

   function To_Pattern
     (This : Instance)
      return Leander.Syntax.Patterns.Reference
   is
   begin
      Leander.Source.Error (This.Location, "invalid pattern");
      return Leander.Syntax.Patterns.Wildcard (This.Location);
   end To_Pattern;

   ---------------
   -- Arguments --
   ---------------

   function Arguments (This : not null Reference) return Reference_Array is
   begin
      if This.all in Applications.Instance'Class then
         declare
            App : Applications.Instance'Class renames
                    Applications.Instance'Class (This.all);
         begin
            return Arguments (App.Function_Part) & App.Argument_Part;
         end;
      else
         return [];
      end if;
   end Arguments;

   ----------------------
   -- Constructor_Name --
   ----------------------

   function Constructor_Name (This : not null Reference) return String is
   begin
      if This.all in Constructors.Instance'Class then
         return Core.To_String (Constructors.Instance'Class (This.all).Conid);
      else
         return "";
      end if;
   end Constructor_Name;

   -------------------
   -- Head_Variable --
   -------------------

   function Head_Variable (This : not null Reference) return String is
   begin
      if This.all in Applications.Instance'Class then
         return Head_Variable
           (Applications.Instance'Class (This.all).Function_Part);
      elsif This.all in Variables.Instance'Class then
         return Variables.Instance'Class (This.all).Variable_Name;
      else
         return "";
      end if;
   end Head_Variable;

   function Application
     (Location    : Leander.Source.Source_Location;
      Left, Right : Reference)
      return Reference
   is (Applications.Application (Location, Left, Right));

   function Constructor
     (Location : Leander.Source.Source_Location;
      Name     : String)
      return Reference
   is (Constructors.Constructor (Location, Name));

   function Integer_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (Literals.Integer_Literal (Location, Image));

   function Float_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (Literals.Float_Literal (Location, Image));

   function Character_Literal
     (Location : Leander.Source.Source_Location;
      Index    : Natural)
      return Reference
   is (Literals.Character_Literal (Location, Index));

   function String_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (Literals.String_Literal (Location, Image));

   function Variable
     (Location : Leander.Source.Source_Location;
      Name     : String)
      return Reference
   is (Variables.Variable (Location, Name));

   function Lambda
     (Location    : Leander.Source.Source_Location;
      Pat         : Leander.Syntax.Patterns.Reference;
      Expr        : not null access constant Instance'Class)
      return Reference
   is (Lambdas.Lambda (Location, Pat, Reference (Expr)));

   function Let
     (Location    : Leander.Source.Source_Location;
      Bindings    : Leander.Syntax.Bindings.Reference;
      Expr        : Reference)
      return Reference
   is (Lets.Let (Location, Bindings, Expr));

   function Pattern_Bind
     (Location : Leander.Source.Source_Location;
      Pattern  : Leander.Syntax.Patterns.Reference;
      Value    : Reference;
      Rest     : Reference;
      Bind     : Reference;
      Fail     : Reference;
      Env      : Leander.Environment.Reference)
      return Reference
   is (Pattern_Binds.Pattern_Bind
         (Location, Pattern, Value, Rest, Bind, Fail, Env));

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference
   is (As_Patterns.As_Pattern (Location, Name, Inner));

   function Record_Construction
     (Location    : Leander.Source.Source_Location;
      Constructor : String;
      Fields      : Field_Expression_Array;
      Env         : Leander.Environment.Reference)
      return Reference
   is (Records.Construction (Location, Constructor, Fields, Env));

   function Record_Update
     (Location : Leander.Source.Source_Location;
      Value    : Reference;
      Fields   : Field_Expression_Array;
      Env      : Leander.Environment.Reference)
      return Reference
   is (Records.Update (Location, Value, Fields, Env));

end Leander.Syntax.Expressions;
