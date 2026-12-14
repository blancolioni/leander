--  Where a module's source comes from: a file, or text that the host
--  supplies (#280).
--
--  A supplied source is known by its module's name, and by a path that
--  names no file, Supplied_Prefix followed by the module's name as a file
--  name would have it: "supplied:Layouts/Tall.hs". Everything that reads a
--  source, or a fact about one, goes through this package with the path,
--  and a supplied source answers as a file would. So a supplied module is
--  loaded, imported, kept up to date and cached as a file is.
--
--  The supplied sources are the process's, as its loaded modules are
--  (Leander.Parser), not a handle's.

with Ada.Streams;

package Leander.Sources is

   Supplied_Prefix : constant String := "supplied:";

   function Header_Module_Name (Text : String) return String;
   --  The name of the module whose source is Text, as its module header
   --  gives it, or "" if Text has no module header. Only comments and
   --  pragmas may come before the header.

   procedure Supply
     (Module : String;
      Text   : String;
      Origin : String);
   --  Make Text the source of the module Module, in place of any file of
   --  that name and any text supplied for it before. Origin names the
   --  source in diagnostics, or, when it is "", the path does.

   procedure Withdraw (Module : String);
   --  Forget the text supplied for Module, if there is any.

   procedure Withdraw_All;

   function Is_Supplied (Module : String) return Boolean;
   --  Whether text is supplied for the module Module.

   function Supplied_Path (Module : String) return String
     with Pre => Is_Supplied (Module);

   function Is_Supplied_Path (Path : String) return Boolean;
   --  Whether Path is the path of a supplied source, whether or not any
   --  text is supplied for it now.

   --  The operations a source's path is given to, for a file or a
   --  supplied source.

   function Exists (Path : String) return Boolean;

   function Full_Name (Path : String) return String;
   --  A file's full name, and a supplied source's path as it is.

   function Base_Name (Path : String) return String;
   --  The last part of the module's name, for a supplied source.

   function Simple_Name (Path : String) return String;

   function Containing_Directory (Path : String) return String;
   --  "" for a supplied source, which is in no directory.

   function Display_Name (Path : String) return String;
   --  What a diagnostic calls the source: its origin, for a supplied
   --  source that has one, and otherwise its path.

   function Read (Path : String) return String;
   --  The source's text, with a carriage return before a line feed taken
   --  out.

   function Size (Path : String) return Natural;
   --  The size of the source as it is stored: the file's, or the text's.

   function Contents
     (Path : String)
      return Ada.Streams.Stream_Element_Array;
   --  The source's bytes as they are stored, for a digest of them.

end Leander.Sources;
