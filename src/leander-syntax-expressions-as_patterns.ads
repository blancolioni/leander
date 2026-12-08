with Leander.Names;

private package Leander.Syntax.Expressions.As_Patterns is

   subtype Parent is Leander.Syntax.Expressions.Instance;
   type Instance is new Parent with private;

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference;

   overriding function To_Core
     (This : Instance)
      return Leander.Core.Expressions.Reference;
   --  Reports that an as-pattern is not an expression, and goes on with
   --  the pattern's inner part, so that the rest is still checked.

private

   type Instance is new Parent with
      record
         Name  : Leander.Names.Leander_Name;
         Inner : Reference;
      end record;

   overriding function To_Pattern
     (This : Instance)
      return Leander.Syntax.Patterns.Reference
   is (Leander.Syntax.Patterns.As_Pattern
         (This.Location,
          Leander.Names.To_String (This.Name),
          This.Inner.To_Pattern));

   function Allocate
     (This : Instance'Class)
      return Reference
   is (Reference (Syntax.Allocate (This)));

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference
   is (Allocate
         (Instance'(Location, Leander.Names.To_Leander_Name (Name), Inner)));

end Leander.Syntax.Expressions.As_Patterns;
