with Ada.Directories;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

package body Leander.Errors is

   use Ada.Strings.Unbounded;

   Seen       : Boolean := False;
   Errors     : Natural := 0;
   Depth      : Natural := 0;
   Echo_All   : Boolean := True;
   Collection : Diagnostic_Vectors.Vector;

   -----------
   -- Clear --
   -----------

   procedure Clear is
   begin
      Seen := False;
   end Clear;

   ---------------
   -- Collected --
   ---------------

   function Collected return Diagnostic_Vectors.Vector is (Collection);

   ----------------
   -- Had_Errors --
   ----------------

   function Had_Errors return Boolean is (Seen);

   -----------------
   -- Error_Count --
   -----------------

   function Error_Count return Natural is (Errors);

   -----------
   -- Image --
   -----------

   function Image (Item : Leander.Diagnostic) return String is

      function Image (N : Natural) return String;
      function Simple_Name return String;

      File_Name : constant String := To_String (Item.Position.File);
      Line      : constant Natural := Item.Position.Line;
      Column    : constant Natural := Item.Position.Column;

      -----------
      -- Image --
      -----------

      function Image (N : Natural) return String is
         S : constant String := N'Image;
      begin
         return S (S'First + 1 .. S'Last);
      end Image;

      -----------------
      -- Simple_Name --
      -----------------

      function Simple_Name return String is
      begin
         return Ada.Directories.Simple_Name (File_Name);
      exception
         when others =>
            --  "user input" and the like are not paths at all.
            return File_Name;
      end Simple_Name;

      Where : constant String :=
                (if File_Name = "" then "" else Simple_Name & ":")
                & (if Line = 0 then "" else Image (Line) & ":")
                & (if Line = 0 or else Column = 0
                   then ""
                   else Image (Column) & ":");
   begin
      return Where & (if Where = "" then "" else " ")
        & (if Item.Is_Warning then "warning: " else "")
        & To_String (Item.Message);
   end Image;

   ----------------
   -- Note_Error --
   ----------------

   procedure Note_Error is
   begin
      Seen := True;
      Errors := Errors + 1;
   end Note_Error;

   ------------
   -- Report --
   ------------

   procedure Report
     (File_Name  : String;
      Line       : Natural;
      Column     : Natural;
      Message    : String;
      Is_Warning : Boolean := False)
   is
      Item : constant Leander.Diagnostic :=
               (Position   => (To_Unbounded_String (File_Name),
                               Line, Column),
                Message    => To_Unbounded_String (Message),
                Is_Warning => Is_Warning);
   begin
      if not Is_Warning then
         Seen := True;
         Errors := Errors + 1;
      end if;

      if Depth > 0 then
         if Collection.Contains (Item) then
            return;
         end if;
         Collection.Append (Item);
         if not Echo_All then
            return;
         end if;
      end if;

      Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, Image (Item));
   end Report;

   ----------------------
   -- Start_Collecting --
   ----------------------

   procedure Start_Collecting (Echo : Boolean) is
   begin
      if Depth = 0 then
         Collection.Clear;
         Echo_All := Echo;
      end if;
      Depth := Depth + 1;
   end Start_Collecting;

   ---------------------
   -- Stop_Collecting --
   ---------------------

   function Stop_Collecting return Boolean is
   begin
      Depth := Depth - 1;
      return Depth = 0;
   end Stop_Collecting;

end Leander.Errors;
