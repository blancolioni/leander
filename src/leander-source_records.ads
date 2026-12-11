with Ada.Streams;
with Interfaces;

package Leander.Source_Records is

   subtype Digest is Interfaces.Unsigned_64;
   --  A 64-bit FNV-1a hash: enough to tell an edited file from the one an
   --  image was written for, which is all it is asked. It is not a
   --  defence against a file made to collide.

   Empty_Digest : constant Digest := 16#CBF2_9CE4_8422_2325#;
   --  The digest of nothing, which Add starts from.

   function Add
     (D     : Digest;
      Bytes : Ada.Streams.Stream_Element_Array)
      return Digest;
   --  D extended by Bytes.

   function Add
     (D : Digest;
      S : String)
      return Digest;
   --  D extended by S's characters, one byte each.

   function Content_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array;
   --  Source_Path's simple name, size and the digest of its contents, as
   --  bytes. Two records are equal for files of the same name and
   --  contents, wherever and whenever they were written: an image records
   --  its source's (#167), so a copied or checked-out file whose time has
   --  changed still has its image, and so does a directory of modules
   --  that has moved, or that was compiled on another machine and
   --  installed (rose#1560).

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
