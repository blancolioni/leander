with Ada.Calendar;
with Ada.Directories;
with Interfaces;

with Leander.Byte_Buffers;

package body Leander.Source_Records is

   -------------------
   -- Source_Record --
   -------------------

   function Source_Record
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
   end Source_Record;

end Leander.Source_Records;
