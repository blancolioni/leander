with Leander.Handles;
with Leander.Names;

package body Leander.Calls is

   function Checked_Name
     (Handle : Leander.Handle'Class;
      Item   : Export)
      return String;
   --  Item's name, if the handle's module still has the export: it may
   --  have loaded another module since Item was found.

   ------------------
   -- Checked_Name --
   ------------------

   function Checked_Name
     (Handle : Leander.Handle'Class;
      Item   : Export)
      return String
   is
   begin
      if not Handle.H.Has_Export (Name (Item)) then
         raise Export_Error with
           "no foreign export " & Name (Item) & " in "
           & Handle.Current_Environment;
      end if;
      return Name (Item);
   end Checked_Name;

   ----------
   -- Call --
   ----------

   function Call
     (Handle    : Leander.Handle'Class;
      Item      : Export;
      Arguments : Leander.Values.Value_Array := [])
      return Leander.Values.Value
   is
      Reports : Collection (Handle.H);
      pragma Unreferenced (Reports);
   begin
      return Handle.H.Call_Export (Checked_Name (Handle, Item), Arguments);
   end Call;

   ------------------
   -- Export_Names --
   ------------------

   function Export_Names
     (Handle   : Leander.Handle'Class;
      Expected : String)
      return Name_Array
   is
      All_Names : constant Leander.Names.Name_Array :=
                    Handle.H.Export_Names;
      Result    : Name_Array (1 .. All_Names'Length);
      Count     : Natural := 0;
   begin
      for N of All_Names loop
         declare
            Export_Name : constant String := Leander.Names.To_String (N);
         begin
            if Is_Export (Handle, Export_Name, Expected) then
               Count := Count + 1;
               Result (Count) :=
                 Ada.Strings.Unbounded.To_Unbounded_String (Export_Name);
            end if;
         end;
      end loop;
      return Result (1 .. Count);
   end Export_Names;

   ----------
   -- Find --
   ----------

   function Find
     (Handle   : Leander.Handle'Class;
      Name     : String;
      Expected : String)
      return Export
   is
   begin
      if not Handle.H.Has_Export (Name) then
         raise Export_Error with
           "no foreign export " & Name & " in "
           & Handle.Current_Environment;
      elsif not Is_Export (Handle, Name, Expected) then
         raise Export_Error with
           "foreign export " & Name & " is not of type " & Expected;
      end if;
      return (Name => Ada.Strings.Unbounded.To_Unbounded_String (Name));
   end Find;

   ---------------
   -- Is_Export --
   ---------------

   function Is_Export
     (Handle   : Leander.Handle'Class;
      Name     : String;
      Expected : String)
      return Boolean
   is
      Reports : Collection (Handle.H);
      pragma Unreferenced (Reports);
   begin
      return Handle.H.Has_Export (Name)
        and then Handle.H.Export_Has_Type (Name, Expected);
   end Is_Export;

   --------------
   -- Try_Call --
   --------------

   function Try_Call
     (Handle    : Leander.Handle'Class;
      Item      : Export;
      Arguments : Leander.Values.Value_Array := [])
      return Call_Outcome
   is
   begin
      return (Succeeded => True,
              Result    => Call (Handle, Item, Arguments));
   exception
      when Argument_Error | Export_Error =>
         raise;
      when E : others =>
         declare
            Failure : constant Outcome := Failure_Of (Handle, E);
         begin
            return (Succeeded => False,
                    Kind      => Failure.Kind,
                    Message   => Failure.Message,
                    Position  => Failure.Position);
         end;
   end Try_Call;

end Leander.Calls;
