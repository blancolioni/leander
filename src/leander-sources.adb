with Ada.Characters.Latin_1;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with Ada.Strings.Unbounded;

package body Leander.Sources is

   use Ada.Strings.Unbounded;

   type Supplied_Source is
      record
         Text   : Unbounded_String;
         Origin : Unbounded_String;
      end record;

   package Source_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Supplied_Source,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   Supplied : Source_Maps.Map;
   --  Keyed by module name.

   function Module_Of (Path : String) return String;
   --  The module whose supplied path is Path.

   function Without_CR (Text : String) return String;
   --  Text with a carriage return before a line feed taken out.

   ---------------
   -- Base_Name --
   ---------------

   function Base_Name (Path : String) return String is
   begin
      if Is_Supplied_Path (Path) then
         declare
            Module : constant String := Module_Of (Path);
            Dot    : constant Natural :=
                       Ada.Strings.Fixed.Index
                         (Module, ".", Ada.Strings.Backward);
         begin
            return (if Dot = 0 then Module
                    else Module (Dot + 1 .. Module'Last));
         end;
      else
         return Ada.Directories.Base_Name (Path);
      end if;
   end Base_Name;

   --------------------------
   -- Containing_Directory --
   --------------------------

   function Containing_Directory (Path : String) return String is
   begin
      if Is_Supplied_Path (Path) then
         return "";
      else
         return Ada.Directories.Containing_Directory (Path);
      end if;
   end Containing_Directory;

   --------------
   -- Contents --
   --------------

   function Contents
     (Path : String)
      return Ada.Streams.Stream_Element_Array
   is
      use Ada.Streams;
   begin
      if Is_Supplied_Path (Path) then
         declare
            Text   : constant String :=
                       To_String (Supplied (Module_Of (Path)).Text);
            Result : Stream_Element_Array
                       (1 .. Stream_Element_Offset (Text'Length));
            Index  : Stream_Element_Offset := 0;
         begin
            for Ch of Text loop
               Index := Index + 1;
               Result (Index) := Character'Pos (Ch);
            end loop;
            return Result;
         end;
      end if;

      declare
         File   : Stream_IO.File_Type;
         Result : Stream_Element_Array
                    (1 .. Stream_Element_Offset (Ada.Directories.Size (Path)));
         Last   : Stream_Element_Offset;
      begin
         Stream_IO.Open (File, Stream_IO.In_File, Path);
         Stream_IO.Read (File, Result, Last);
         Stream_IO.Close (File);
         return Result (1 .. Last);
      exception
         when others =>
            if Stream_IO.Is_Open (File) then
               Stream_IO.Close (File);
            end if;
            raise;
      end;
   end Contents;

   ------------------
   -- Display_Name --
   ------------------

   function Display_Name (Path : String) return String is
   begin
      if Is_Supplied_Path (Path)
        and then Supplied.Contains (Module_Of (Path))
        and then Length (Supplied (Module_Of (Path)).Origin) > 0
      then
         return To_String (Supplied (Module_Of (Path)).Origin);
      else
         return Path;
      end if;
   end Display_Name;

   ------------
   -- Exists --
   ------------

   function Exists (Path : String) return Boolean is
   begin
      if Is_Supplied_Path (Path) then
         return Supplied.Contains (Module_Of (Path));
      else
         return Ada.Directories.Exists (Path);
      end if;
   end Exists;

   ---------------
   -- Full_Name --
   ---------------

   function Full_Name (Path : String) return String is
   begin
      if Is_Supplied_Path (Path) then
         return Path;
      else
         return Ada.Directories.Full_Name (Path);
      end if;
   end Full_Name;

   ------------------------
   -- Header_Module_Name --
   ------------------------

   function Header_Module_Name (Text : String) return String is
      Index : Positive := Text'First;

      function At_Text (S : String) return Boolean
      is (Index + S'Length - 1 <= Text'Last
          and then Text (Index .. Index + S'Length - 1) = S);

      function Is_Name_Character (Ch : Character) return Boolean
      is (Ch in 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | ''');

      procedure Skip_Block_Comment;
      --  Skip a block comment or a pragma, nested ones in it included.

      ------------------------
      -- Skip_Block_Comment --
      ------------------------

      procedure Skip_Block_Comment is
         Depth : Natural := 0;
      begin
         loop
            if Index > Text'Last then
               return;
            elsif At_Text ("{-") then
               Depth := Depth + 1;
               Index := Index + 2;
            elsif At_Text ("-}") then
               Depth := Depth - 1;
               Index := Index + 2;
               if Depth = 0 then
                  return;
               end if;
            else
               Index := Index + 1;
            end if;
         end loop;
      end Skip_Block_Comment;

   begin
      --  What may come before the header: white space, line comments,
      --  block comments and pragmas.
      loop
         if Index > Text'Last then
            return "";
         elsif Text (Index) in ' ' | Ada.Characters.Latin_1.HT
                             | Ada.Characters.Latin_1.CR
                             | Ada.Characters.Latin_1.LF
                             | Ada.Characters.Latin_1.FF
         then
            Index := Index + 1;
         elsif At_Text ("--") then
            while Index <= Text'Last
              and then Text (Index) /= Ada.Characters.Latin_1.LF
            loop
               Index := Index + 1;
            end loop;
         elsif At_Text ("{-") then
            Skip_Block_Comment;
         else
            exit;
         end if;
      end loop;

      if not At_Text ("module")
        or else (Index + 6 <= Text'Last
                 and then Is_Name_Character (Text (Index + 6)))
      then
         return "";
      end if;
      Index := Index + 6;

      while Index <= Text'Last
        and then Text (Index) in ' ' | Ada.Characters.Latin_1.HT
                               | Ada.Characters.Latin_1.CR
                               | Ada.Characters.Latin_1.LF
      loop
         Index := Index + 1;
      end loop;

      --  A module name: conids joined by dots.
      declare
         Start : constant Positive := Index;
      begin
         loop
            if Index > Text'Last or else Text (Index) not in 'A' .. 'Z' then
               return "";
            end if;
            while Index <= Text'Last
              and then Is_Name_Character (Text (Index))
            loop
               Index := Index + 1;
            end loop;
            exit when Index > Text'Last
              or else Text (Index) /= '.'
              or else Index = Text'Last
              or else Text (Index + 1) not in 'A' .. 'Z';
            Index := Index + 1;
         end loop;
         return Text (Start .. Index - 1);
      end;
   end Header_Module_Name;

   -----------------
   -- Is_Supplied --
   -----------------

   function Is_Supplied (Module : String) return Boolean is
   begin
      return Supplied.Contains (Module);
   end Is_Supplied;

   ----------------------
   -- Is_Supplied_Path --
   ----------------------

   function Is_Supplied_Path (Path : String) return Boolean is
   begin
      return Path'Length > Supplied_Prefix'Length
        and then Path (Path'First .. Path'First + Supplied_Prefix'Length - 1)
                   = Supplied_Prefix;
   end Is_Supplied_Path;

   ---------------
   -- Module_Of --
   ---------------

   function Module_Of (Path : String) return String is
      Name : String :=
               Path (Path'First + Supplied_Prefix'Length .. Path'Last);
      Last : Natural := Name'Last;
   begin
      if Name'Length > 3 and then Name (Name'Last - 2 .. Name'Last) = ".hs"
      then
         Last := Name'Last - 3;
      end if;
      for Ch of Name loop
         if Ch = '/' then
            Ch := '.';
         end if;
      end loop;
      return Name (Name'First .. Last);
   end Module_Of;

   ----------
   -- Read --
   ----------

   function Read (Path : String) return String is
      Bytes : constant Ada.Streams.Stream_Element_Array := Contents (Path);
      Text  : String (1 .. Bytes'Length);
      Index : Natural := 0;
   begin
      for B of Bytes loop
         Index := Index + 1;
         Text (Index) := Character'Val (B);
      end loop;
      return Without_CR (Text);
   end Read;

   -----------------
   -- Simple_Name --
   -----------------

   function Simple_Name (Path : String) return String is
   begin
      if Is_Supplied_Path (Path) then
         return Base_Name (Path) & ".hs";
      else
         return Ada.Directories.Simple_Name (Path);
      end if;
   end Simple_Name;

   ----------
   -- Size --
   ----------

   function Size (Path : String) return Natural is
   begin
      if Is_Supplied_Path (Path) then
         return Length (Supplied (Module_Of (Path)).Text);
      else
         return Natural (Ada.Directories.Size (Path));
      end if;
   end Size;

   ------------
   -- Supply --
   ------------

   procedure Supply
     (Module : String;
      Text   : String;
      Origin : String)
   is
   begin
      Supplied.Include
        (Module,
         (Text   => To_Unbounded_String (Text),
          Origin => To_Unbounded_String (Origin)));
   end Supply;

   -------------------
   -- Supplied_Path --
   -------------------

   function Supplied_Path (Module : String) return String is
      Name : String := Module;
   begin
      for Ch of Name loop
         if Ch = '.' then
            Ch := '/';
         end if;
      end loop;
      return Supplied_Prefix & Name & ".hs";
   end Supplied_Path;

   ----------------
   -- Without_CR --
   ----------------

   function Without_CR (Text : String) return String is
      Result : String (1 .. Text'Length);
      Last   : Natural := 0;
   begin
      for I in Text'Range loop
         if Text (I) = Ada.Characters.Latin_1.CR
           and then I < Text'Last
           and then Text (I + 1) = Ada.Characters.Latin_1.LF
         then
            null;
         else
            Last := Last + 1;
            Result (Last) := Text (I);
         end if;
      end loop;
      return Result (1 .. Last);
   end Without_CR;

   --------------
   -- Withdraw --
   --------------

   procedure Withdraw (Module : String) is
   begin
      Supplied.Exclude (Module);
   end Withdraw;

   ------------------
   -- Withdraw_All --
   ------------------

   procedure Withdraw_All is
   begin
      Supplied.Clear;
   end Withdraw_All;

end Leander.Sources;
