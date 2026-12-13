with Ada.Strings.Unbounded;

with Leander.Values;

package Leander.Calls is

   --  A host calls a program's foreign exports (ADR 0004, section 4): it
   --  finds an export by its name, checked once against the type the host
   --  expects, then calls it with values, as often as it likes. A call
   --  builds its arguments in the machine, applies the export's binding
   --  and evaluates it once, and reads the result back; nothing is parsed
   --  or compiled. The export forces its whole result, so the handle's
   --  step limit and minimum free space bound the whole call.

   Export_Error : exception;
   --  Raised by Find, and by a call, when the handle's module has no
   --  export of the name, or not of the expected type.

   Argument_Error : exception renames Leander.Values.Argument_Error;
   --  Raised by a call whose arguments are not values of the export's
   --  argument types, before anything runs: a mistake in the host.

   type Export is private;

   function Name (Item : Export) return String;

   function Is_Export
     (Handle   : Leander.Handle'Class;
      Name     : String;
      Expected : String)
      return Boolean;
   --  Whether the handle's module, or a module it imports, has the export
   --  Name, of type Expected. Expected is written as in Haskell, and read
   --  as the handle's module reads its own types, synonyms included.
   --  Raises Compile_Error if Expected is not a type; why is in the
   --  handle's Diagnostics.

   function Find
     (Handle   : Leander.Handle'Class;
      Name     : String;
      Expected : String)
      return Export;
   --  The export Name, which Is_Export. Raises Export_Error if it is not.

   type Name_Array is
     array (Positive range <>) of Ada.Strings.Unbounded.Unbounded_String;

   function Export_Names
     (Handle   : Leander.Handle'Class;
      Expected : String)
      return Name_Array;
   --  The name of every export of type Expected, in no particular order:
   --  for a host that offers whatever the program provides of a kind.

   type Call_Outcome (Succeeded : Boolean := True) is
      record
         case Succeeded is
            when True =>
               Result : Leander.Values.Value;
            when False =>
               Kind     : Failure_Kind := Internal_Error;
               Message  : Ada.Strings.Unbounded.Unbounded_String;
               Position : Source_Position;
               --  As in an Outcome.
         end case;
      end record;

   function Try_Call
     (Handle    : Leander.Handle'Class;
      Item      : Export;
      Arguments : Leander.Values.Value_Array := [])
      return Call_Outcome;
   --  Call Item with Arguments, and return its result or why it failed,
   --  as Try_Evaluate does. The handle can call again either way. Raises
   --  Argument_Error and Export_Error, which are the host's mistakes.

   function Call
     (Handle    : Leander.Handle'Class;
      Item      : Export;
      Arguments : Leander.Values.Value_Array := [])
      return Leander.Values.Value;
   --  As Try_Call, but raising as Evaluate does when the call fails.

private

   type Export is
      record
         Name : Ada.Strings.Unbounded.Unbounded_String;
      end record;

   function Name (Item : Export) return String
   is (Ada.Strings.Unbounded.To_String (Item.Name));

end Leander.Calls;
