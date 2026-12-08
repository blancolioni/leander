with Leander.Names;

private package Leander.Syntax.Patterns.As_Patterns is

   subtype Parent is Leander.Syntax.Patterns.Instance;
   type Instance is new Parent with private;

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference;

private

   type Instance is new Parent with
      record
         Name  : Leander.Names.Leander_Name;
         Inner : Reference;
      end record;

   overriding function Is_As (This : Instance) return Boolean is (True);

   overriding function As_Name (This : Instance) return String
   is (Leander.Names.To_String (This.Name));

   overriding function As_Inner (This : Instance) return Reference
   is (This.Inner);

   overriding function To_Core
     (This : Instance)
      return Leander.Core.Patterns.Reference
   is (raise Constraint_Error with
         Leander.Source.Show (This.Location)
       & ": an as-pattern is matched only in an equation");
   --  Guards.Lower stages every equation with an as-pattern, and staging
   --  takes the as-pattern apart, so none is left to be made core.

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

end Leander.Syntax.Patterns.As_Patterns;
