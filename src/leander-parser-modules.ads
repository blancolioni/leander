private package Leander.Parser.Modules is

   function Scan_Module_Header return String;
   --  Consume the "module <name>" that opens a source file and return the
   --  dotted module name. Must be called on a freshly opened file, before
   --  Parse_Module, which continues from the export list or the "where".
   --  Returns "" after reporting the error if the file does not begin with
   --  a module header.

   function Parse_Module
     (Context  : in out Parse_Context'Class;
      Name     : String;
      From_Dir : String)
     return Leander.Environment.Reference;
   --  Parse the rest of the module whose header Scan_Module_Header has
   --  already consumed. Name is that header's name, which is what the
   --  module's environment is called. From_Dir is the directory holding
   --  this module's own source, which is the first place an import
   --  declaration looks for the module it names.

   function Load_Image
     (Context  : in out Parse_Context'Class;
      Name     : String;
      Source   : String;
      Image    : String;
      From_Dir : String)
      return Leander.Environment.Reference;
   --  The module Name, whose header Scan_Module_Header has consumed, built
   --  from the image at Image instead of compiled from Source; or null,
   --  if that image is not for Source as it is now, or for the modules it
   --  imports as they are now. The image's import declarations are made
   --  as the source's would be, which loads those modules, and then what
   --  the module declares is taken from the image (#167).

end Leander.Parser.Modules;
