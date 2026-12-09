with Leander.Syntax.Patterns.As_Patterns;
with Leander.Syntax.Patterns.Constructors;
with Leander.Syntax.Patterns.Literals;
with Leander.Syntax.Patterns.Records;
with Leander.Syntax.Patterns.Variables;

package body Leander.Syntax.Patterns is

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference
   is (As_Patterns.As_Pattern (Location, Name, Inner));

   function Constructor
     (Location  : Leander.Source.Source_Location;
      Name      : String;
      Arguments : Reference_Array)
      return Reference
   is (Constructors.Constructor (Location, Name, Arguments));

   function Head (This : not null access constant Instance)
                  return Reference
   is (Reference (This));

   function Integer_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (Literals.Integer_Literal (Location, Image));

   function Character_Literal
     (Location : Leander.Source.Source_Location;
      Index    : Natural)
      return Reference
   is (Literals.Character_Literal (Location, Index));

   function String_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (if Image = ""
       then Constructor (Location, "[]", [])
       else Constructor
         (Location, ":",
          [Character_Literal (Location, Character'Pos (Image (Image'First))),
           String_Literal (Location, Image (Image'First + 1 .. Image'Last))]));
   --  A string is a list of characters, and so is its pattern: "ab" is
   --  'a' : 'b' : [], which is matched one character at a time like any
   --  nested pattern (Haskell 2010, section 3.17; #190).

   function Float_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference
   is (Literals.Float_Literal (Location, Image));

   function Variable
     (Location : Leander.Source.Source_Location;
      Name     : String)
      return Reference
   is (Variables.Variable (Location, Name));

   function Wildcard
     (Location : Leander.Source.Source_Location)
      return Reference
   is (Variables.Variable (Location, "_"));

   function Record_Pattern
     (Location    : Leander.Source.Source_Location;
      Constructor : String;
      Fields      : Field_Pattern_Array;
      Env         : Leander.Environment.Reference)
      return Reference
   is (Records.Record_Pattern (Location, Constructor, Fields, Env));

end Leander.Syntax.Patterns;
