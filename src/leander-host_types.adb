package body Leander.Host_Types is

   ------------------
   -- Has_Variable --
   ------------------

   function Has_Variable (T : Reference) return Boolean is
   begin
      if T.Is_Constructor then
         return False;
      elsif T.Is_Application then
         return Has_Variable (T.Left) or else Has_Variable (T.Right);
      else
         return True;
      end if;
   end Has_Variable;

   ---------------
   -- Is_Action --
   ---------------

   function Is_Action (T : Reference) return Boolean is
   begin
      return T.Is_Application and then Type_Name (T.Left) = "IO";
   end Is_Action;

   --------------------
   -- Is_Export_Type --
   --------------------

   function Is_Export_Type (T : Reference) return Boolean is
   begin
      if Is_Function (T) then
         return Is_Host_Value (T.Left.Right)
           and then Is_Export_Type (T.Right);
      else
         return Is_Host_Result (T);
      end if;
   end Is_Export_Type;

   -----------------
   -- Is_Function --
   -----------------

   function Is_Function (T : Reference) return Boolean is
   begin
      return T.Is_Application
        and then T.Left.Is_Application
        and then Type_Name (T.Left.Left) = "(->)";
   end Is_Function;

   --------------------
   -- Is_Host_Result --
   --------------------

   function Is_Host_Result (T : Reference) return Boolean is
   begin
      return Is_Host_Value (T)
        or else (Is_Action (T) and then Is_Host_Value (T.Right));
   end Is_Host_Result;

   -------------------
   -- Is_Host_Value --
   -------------------

   function Is_Host_Value (T : Reference) return Boolean is
   begin
      if T.Is_Constructor then
         return Type_Name (T) in "Int" | "Double" | "Char" | "Bool" | "()";
      elsif Is_List (T) then
         return Is_Host_Value (T.Right);
      elsif Is_Tuple (T) then
         return (for all Field of Tuple_Fields (T) => Is_Host_Value (Field));
      else
         return False;
      end if;
   end Is_Host_Value;

   -------------
   -- Is_List --
   -------------

   function Is_List (T : Reference) return Boolean is
   begin
      return T.Is_Application and then Type_Name (T.Left) = "[]";
   end Is_List;

   --------------
   -- Is_Tuple --
   --------------

   function Is_Tuple (T : Reference) return Boolean is
      Cursor : Reference := T;
      Count  : Natural := 0;
   begin
      while Cursor.Is_Application loop
         Count := Count + 1;
         Cursor := Cursor.Left;
      end loop;

      declare
         Name : constant String := Type_Name (Cursor);
      begin
         return Count >= 2
           and then Name'Length = Count + 1
           and then Name (Name'First) = '('
           and then Name (Name'Last) = ')'
           and then (for all I in Name'First + 1 .. Name'Last - 1 =>
                       Name (I) = ',');
      end;
   end Is_Tuple;

   ------------------
   -- Tuple_Fields --
   ------------------

   function Tuple_Fields
     (T : Reference)
      return Leander.Core.Types.Type_Array
   is
      Count  : Natural := 0;
      Cursor : Reference := T;
   begin
      while Cursor.Is_Application loop
         Count := Count + 1;
         Cursor := Cursor.Left;
      end loop;
      return Fields : Leander.Core.Types.Type_Array (1 .. Count) :=
        [others => T]
      do
         Cursor := T;
         for I in reverse Fields'Range loop
            Fields (I) := Cursor.Right;
            Cursor := Cursor.Left;
         end loop;
      end return;
   end Tuple_Fields;

   ---------------
   -- Type_Name --
   ---------------

   function Type_Name (T : Reference) return String is
   begin
      if T.Is_Constructor then
         return Leander.Core.To_String (T.Constructor.Id);
      else
         return "";
      end if;
   end Type_Name;

end Leander.Host_Types;
