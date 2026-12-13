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

   --  A foreign export (ADR 0004) is compiled as a binding of its own,
   --  named for the export. The name has letters in it, so a module
   --  prefixes it with its own name like any other, and angle brackets,
   --  so no source can write it.

   function Export_Binding (Export_Name : String) return String
   is ("export<" & Export_Name & ">");

   function Is_Export_Binding (Name : String) return Boolean
   is (Name'Length > 8
       and then Name (Name'First .. Name'First + 6) = "export<"
       and then Name (Name'Last) = '>');
   --  Whether Name, without a module prefix, is an export's binding.

   function Export_Of_Binding (Name : String) return String
   is (Name (Name'First + 7 .. Name'Last - 1))
     with Pre => Is_Export_Binding (Name);

private

   type Leander_Name is new Positive;

end Leander.Names;
