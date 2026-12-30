--  The types a host exchanges with a Haskell program through a foreign
--  export (ADR 0004, section 1), and their shapes: what the parser checks
--  an export's type against, what Leander.Handles builds and reads values
--  by, and what Leander.Bindings writes in Ada.

with Leander.Core.Types;

package Leander.Host_Types is

   subtype Reference is Leander.Core.Types.Reference;

   function Type_Name (T : Reference) return String;
   --  The name of the type constructor T, or "" when T is no constructor.
   --  The machine's types and the Prelude's data types are named without
   --  their module.

   function Is_Function (T : Reference) return Boolean;
   --  Whether T is a function type, a -> b.

   function Is_Action (T : Reference) return Boolean;
   --  Whether T is an action, IO a.

   function Is_List (T : Reference) return Boolean;
   --  Whether T is a list type, [a].

   function Is_Tuple (T : Reference) return Boolean;
   --  Whether T is a tuple type, (a1, .., an) with n at least 2.

   function Tuple_Fields
     (T : Reference)
      return Leander.Core.Types.Type_Array
     with Pre => Is_Tuple (T);
   --  The types of the fields of T, in order.

   function Has_Variable (T : Reference) return Boolean;
   --  Whether T has a type variable anywhere in it.

   function Is_Host_Value (T : Reference) return Boolean;
   --  Whether T is a type whose values a host builds and reads: Int,
   --  Double, Char, Bool, (), and lists and tuples of these.

   function Is_Host_Result (T : Reference) return Boolean;
   --  Whether T can be an export's result: a host value, or an action
   --  whose result is one.

   function Is_Export_Type (T : Reference) return Boolean;
   --  Whether T can be an export's type: host values as its arguments,
   --  and a host result as its result. Only the result can be an action.

end Leander.Host_Types;
