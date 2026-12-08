package Leander.Names is

   type Leander_Name is private;

   function To_Leander_Name (S : String) return Leander_Name
     with Inline_Always;

   function To_String (N : Leander_Name) return String
     with Inline_Always;

   type Name_Array is array (Positive range <>) of Leander_Name;

   function New_Name return Leander_Name;

   function Is_Generated (Name : String) return Boolean;
   --  Whether Name, or its last component after a module prefix, is one
   --  New_Name made, alone or in a recursive group's "$group" name. Such a
   --  name depends on the order things were compiled in, so it means
   --  nothing to another process (#167).

   function Intersection (Left, Right : Name_Array) return Name_Array;

private

   type Leander_Name is new Positive;

end Leander.Names;
