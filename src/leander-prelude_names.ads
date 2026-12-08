package Leander.Prelude_Names is

   --  Code the compiler generates -- do, list comprehensions, arithmetic
   --  sequences, if, deriving, a statement's runIO -- refers to the
   --  Prelude's entities, whatever the module being compiled declares or
   --  imports (Haskell 2010, chapter 3; #222).  It names them by the key
   --  that module holds them under, which depends only on which module
   --  it is.

   function Key (Name : String) return String;
   --  The key the module being compiled holds the Prelude's Name under:
   --  Name itself in the Prelude, and "Prelude." & Name in any other
   --  module, which holds that however its Prelude import reads.

   function Compiling return String;
   --  The name of the module being compiled.

   procedure Set_Compiling (Module : String);
   --  Parse_Module sets this for a module's own parse, and puts back what
   --  it was, around a nested load as well; Handles.Compile sets it for
   --  an expression evaluated in a module.

end Leander.Prelude_Names;
