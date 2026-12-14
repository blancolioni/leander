with Ada.Calendar;
with Ada.Directories;

with Leander.Byte_Buffers;
with Leander.Sources;

package body Leander.Source_Records is

   use type Interfaces.Unsigned_64;

   FNV_Prime : constant Digest := 16#0000_0100_0000_01B3#;

   function Contents_Digest (Path : String) return Digest;
   --  The digest of the source at Path's contents (Leander.Sources).

   function File_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array;
   --  Source_Record for a file: its full name, size and modification
   --  time.

   ---------
   -- Add --
   ---------

   function Add
     (D     : Digest;
      Bytes : Ada.Streams.Stream_Element_Array)
      return Digest
   is
      Result : Digest := D;
   begin
      for B of Bytes loop
         Result := (Result xor Digest (B)) * FNV_Prime;
      end loop;
      return Result;
   end Add;

   ---------
   -- Add --
   ---------

   function Add
     (D : Digest;
      S : String)
      return Digest
   is
      Result : Digest := D;
   begin
      for Ch of S loop
         Result := (Result xor Digest (Character'Pos (Ch))) * FNV_Prime;
      end loop;
      return Result;
   end Add;

   --------------------
   -- Content_Record --
   --------------------

   function Content_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array
   is
      W : Leander.Byte_Buffers.Writer;
   begin
      W.Put_String (Leander.Sources.Simple_Name (Source_Path));
      W.Put_U64 (Interfaces.Unsigned_64 (Leander.Sources.Size (Source_Path)));
      W.Put_U64 (Contents_Digest (Source_Path));
      return W.To_Bytes;
   end Content_Record;

   ---------------------
   -- Contents_Digest --
   ---------------------

   function Contents_Digest (Path : String) return Digest is
   begin
      return Add (Empty_Digest, Leander.Sources.Contents (Path));
   end Contents_Digest;

   -------------------
   -- Source_Record --
   -------------------

   function Source_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array
   is
   begin
      --  A supplied source has no time, and is known by its text instead
      --  (#280).
      if Leander.Sources.Is_Supplied_Path (Source_Path) then
         declare
            W : Leander.Byte_Buffers.Writer;
         begin
            W.Put_String (Source_Path);
            W.Put_U64
              (Interfaces.Unsigned_64 (Leander.Sources.Size (Source_Path)));
            W.Put_U64 (Contents_Digest (Source_Path));
            return W.To_Bytes;
         end;
      end if;

      return File_Record (Source_Path);
   end Source_Record;

   -----------------
   -- File_Record --
   -----------------

   function File_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array
   is
      Time    : constant Ada.Calendar.Time :=
                  Ada.Directories.Modification_Time (Source_Path);
      Year    : Ada.Calendar.Year_Number;
      Month   : Ada.Calendar.Month_Number;
      Day     : Ada.Calendar.Day_Number;
      Seconds : Ada.Calendar.Day_Duration;
      Tick    : constant Duration := Duration'Small;
      W       : Leander.Byte_Buffers.Writer;
   begin
      Ada.Calendar.Split (Time, Year, Month, Day, Seconds);
      W.Put_String (Ada.Directories.Full_Name (Source_Path));
      W.Put_U64
        (Interfaces.Unsigned_64 (Ada.Directories.Size (Source_Path)));
      W.Put_U32 (Year);
      W.Put_U8 (Month);
      W.Put_U8 (Day);
      W.Put_U64 (Interfaces.Unsigned_64 (Long_Long_Integer (Seconds / Tick)));
      return W.To_Bytes;
   end File_Record;

end Leander.Source_Records;
