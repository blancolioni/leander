with Ada.Streams;

package Leander.Source_Records is

   function Source_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array;
   --  Source_Path's full name, size and modification time, as bytes. Two
   --  records are equal only for the same file, unchanged: an image
   --  records its source's (#183), and the module cache its modules'
   --  (#194). The time is as Ada.Calendar.Split gives it, to the
   --  nanosecond: Ada.Calendar is all it needs, which matters on a host
   --  whose runtime has little more (Rose).

end Leander.Source_Records;
