--  Ada bindings generated from a module (ADR 0004, section 5): what
--  leander --ada-binding writes.
--
--  A module's kinds are what a host calls. Each of the module's own type
--  synonyms for a function type or an action is a kind, named after the
--  synonym, and so is each of its own foreign exports, named after the
--  export. Its other synonyms help: a tuple or a list type that one of
--  them names is written in Ada under its name.
--
--  For each kind the binding has a private type for a found export of
--  that type, a Find, a list of the names that have the type, and a Call
--  over Leander.Calls that takes and returns Ada types. A tuple is a
--  record, with fields F1 .. Fn, and a list an unconstrained array. A
--  string is String as an argument or a result, and Unbounded_String in a
--  record or an array. A list of lists, a list of (), and a list or a
--  tuple in a tuple are not written: a host uses Leander.Calls for those.

with Ada.Strings.Unbounded;

package Leander.Bindings is

   Binding_Error : exception;
   --  The module can't be bound: its message says why.

   type Binding_Text is
      record
         Package_Name   : Ada.Strings.Unbounded.Unbounded_String;
         Spec           : Ada.Strings.Unbounded.Unbounded_String;
         Implementation : Ada.Strings.Unbounded.Unbounded_String;
      end record;
   --  A generated package: its name, and the text of its spec and body.

   function Default_Package_Name (Module_Name : String) return String;
   --  The package a module is bound to when none is named: the module's
   --  name with its dots as underscores, and _Binding after it, so that
   --  Trellis.Host is bound to Trellis_Host_Binding. The name is not a
   --  child unit, which would need an Ada parent of the module's name.

   function Generate
     (Handle       : Leander.Handle'Class;
      Package_Name : String := "")
      return Binding_Text;
   --  The binding of Handle's module, as the package Package_Name, or by
   --  default Default_Package_Name of the module. Raises Binding_Error if
   --  the module has no kinds, or has one that can't be written in Ada.

   function File_Name
     (Package_Name : String;
      Extension    : String)
      return String;
   --  GNAT's name for the file of Package_Name with Extension: in lower
   --  case, with its dots as hyphens.

   procedure Write
     (Source_Path  : String;
      Package_Name : String;
      Directory    : String;
      Core_Size    : Natural);
   --  Load the module at Source_Path into a new handle of Core_Size cells,
   --  and write its binding's spec and body to Directory, or to the
   --  current directory when Directory is "". Raises Binding_Error if the
   --  module does not compile, or can't be bound.

end Leander.Bindings;
