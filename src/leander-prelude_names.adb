with Ada.Strings.Unbounded;

package body Leander.Prelude_Names is

   use Ada.Strings.Unbounded;

   Current : Unbounded_String;

   ---------------
   -- Compiling --
   ---------------

   function Compiling return String is
   begin
      return To_String (Current);
   end Compiling;

   ---------
   -- Key --
   ---------

   function Key (Name : String) return String is
   begin
      return (if Current = "Prelude" then Name else "Prelude." & Name);
   end Key;

   -------------------
   -- Set_Compiling --
   -------------------

   procedure Set_Compiling (Module : String) is
   begin
      Current := To_Unbounded_String (Module);
   end Set_Compiling;

end Leander.Prelude_Names;
