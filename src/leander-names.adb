with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Strings.Hash;

package body Leander.Names is

   Next_Name : Natural := 0;

   package Name_Vectors is
     new Ada.Containers.Indefinite_Vectors
       (Leander_Name, String);

   Name_Vector : Name_Vectors.Vector;

   package Name_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Leander_Name,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   Name_Index : Name_Maps.Map;
   --  Each name's position in Name_Vector, so that interning one does
   --  not search them all: canonical names (#166) more than double how
   --  many there are.

   ------------------
   -- Intersection --
   ------------------

   function Intersection (Left, Right : Name_Array) return Name_Array is
      Result : Leander.Names.Name_Array (1 .. Left'Length + Right'Length) := [others => 1];
      Last   : Natural := 0;
      Found  : Boolean;
   begin
      for I in Left'Range loop
         Found := False;
         for J in 1 .. Last loop
            if Result (J) = Left (I) then
               Found := True;
               exit;
            end if;
         end loop;
         if not Found then
            for J in Right'Range loop
               if Left (I) = Right (J) then
                  Last := Last + 1;
                  Result (Last) := Left (I);
                  exit;
               end if;
            end loop;
         end if;
      end loop;

      for I in Right'Range loop
         Found := False;
         for J in 1 .. Last loop
            if Result (J) = Right (I) then
               Found := True;
               exit;
            end if;
         end loop;
         if not Found then
            for J in Left'Range loop
               if Right (I) = Left (J) then
                  Last := Last + 1;
                  Result (Last) := Right (I);
                  exit;
               end if;
            end loop;
         end if;
      end loop;
      return Result (1 .. Last);
   end Intersection;

   --------------
   -- New_Name --
   --------------

   function New_Name return Leander_Name is
      Img : String := Next_Name'Image;
   begin
      Img (Img'First) := '_';
      Next_Name := Next_Name + 1;
      return To_Leander_Name (Img);
   end New_Name;

   ---------------------
   -- To_Leander_Name --
   ---------------------

   function To_Leander_Name (S : String) return Leander_Name is
      Position : constant Name_Maps.Cursor := Name_Index.Find (S);
   begin
      if Name_Maps.Has_Element (Position) then
         return Name_Maps.Element (Position);
      end if;
      Name_Vector.Append (S);
      Name_Index.Insert (S, Name_Vector.Last_Index);
      return Name_Vector.Last_Index;
   end To_Leander_Name;

   ---------------
   -- To_String --
   ---------------

   function To_String (N : Leander_Name) return String is
   begin
      return Name_Vector (N);
   end To_String;

end Leander.Names;
