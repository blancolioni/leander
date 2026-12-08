with Leander.Core.Patterns;
with Leander.Environment;
with Leander.Names;

package Leander.Syntax.Patterns is

   subtype Parent is Leander.Syntax.Instance;
   type Instance is abstract new Parent with private;
   type Reference is access constant Instance'Class;
   type Reference_Array is array (Positive range <>) of Reference;

   function Is_Variable (This : Instance) return Boolean;
   function Is_Constructor (This : Instance) return Boolean;
   function Is_Literal (This : Instance) return Boolean;
   function Is_As (This : Instance) return Boolean;

   function Variable_Name (This : Instance) return String
     with Pre'Class => This.Is_Variable;

   function Constructor_Name (This : Instance) return String
     with Pre'Class => This.Is_Constructor;

   function Constructor_Args (This : Instance) return Reference_Array
     with Pre'Class => This.Is_Constructor;

   function Literal_Class (This : Instance) return Syntax.Literal_Class
     with Pre'Class => This.Is_Literal;

   function Literal (This : Instance) return String
     with Pre'Class => This.Is_Literal;

   function As_Name (This : Instance) return String
     with Pre'Class => This.Is_As;

   function As_Inner (This : Instance) return Reference
     with Pre'Class => This.Is_As;

   function Head (This : not null access constant Instance)
                  return Reference;

   function Variable
     (Location : Leander.Source.Source_Location;
      Name     : String)
      return Reference;

   function Wildcard
     (Location : Leander.Source.Source_Location)
      return Reference;

   function Constructor
     (Location  : Leander.Source.Source_Location;
      Name      : String;
      Arguments : Reference_Array)
      return Reference;

   function Integer_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference;

   function Character_Literal
     (Location : Leander.Source.Source_Location;
      Index    : Natural)
      return Reference;

   function String_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference;

   function Float_Literal
     (Location : Leander.Source.Source_Location;
      Image    : String)
      return Reference;

   type Field_Pattern is
      record
         Label   : Leander.Names.Leander_Name;
         Pattern : Reference;
      end record;

   type Field_Pattern_Array is array (Positive range <>) of Field_Pattern;

   function Record_Pattern
     (Location    : Leander.Source.Source_Location;
      Constructor : String;
      Fields      : Field_Pattern_Array;
      Env         : Leander.Environment.Reference)
      return Reference;

   function As_Pattern
     (Location : Leander.Source.Source_Location;
      Name     : String;
      Inner    : Reference)
      return Reference;
   --  Name@Inner (Haskell 2010, section 3.17; #186): matches what Inner
   --  matches, and binds Name to the whole value as well.  It is matched
   --  only by Leander.Syntax.Bindings.Guards, which binds Name to the
   --  variable the value is in and then matches that against Inner.
   --  C { f1 = p1, ... } (Haskell 2010, section 3.17.1; #33): a
   --  constructor pattern whose fields not named are wildcards.  Its
   --  positions are worked out when they are asked for, from Env, so that
   --  the type may be declared after the pattern.

   function To_Core (This : Instance) return Leander.Core.Patterns.Reference
                     is abstract;

private

   type Instance is abstract new Parent with
      record
         null;
      end record;

   function Is_Variable (This : Instance) return Boolean is (False);
   function Is_Constructor (This : Instance) return Boolean is (False);
   function Is_Literal (This : Instance) return Boolean is (False);
   function Is_As (This : Instance) return Boolean is (False);

   function Variable_Name (This : Instance) return String is ("");
   function Constructor_Name (This : Instance) return String is ("");
   function Constructor_Args (This : Instance) return Reference_Array is ([]);
   function Literal_Class (This : Instance) return Syntax.Literal_Class
   is (Syntax.Integer_Literal);
   function Literal (This : Instance) return String
   is ("");
   function As_Name (This : Instance) return String
   is ("");
   function As_Inner (This : Instance) return Reference
   is (null);

end Leander.Syntax.Patterns;
