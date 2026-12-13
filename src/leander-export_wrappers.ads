with Leander.Calculus;
with Leander.Core.Types;

package Leander.Export_Wrappers is

   --  A foreign export's binding forces its whole result (ADR 0004,
   --  section 2), so that one evaluation does the whole call within the
   --  handle's limits, and a host reads the result without running any
   --  more of the program.

   function Wrapper
     (Signature : Leander.Core.Types.Reference;
      Run_IO    : String)
      return Leander.Calculus.Tree;
   --  A function of an export's entity, of type Signature, which applies
   --  it to the export's arguments and forces the result: a list's spine
   --  and each element, each field of a tuple. A result of type IO t is
   --  run first with Run_IO, the name runIO is linked by, and its t is
   --  forced. Signature has passed the checks of ADR 0004, section 1.
   --
   --  Each part is forced where it is, and the result is the value the
   --  entity returned: the machine updates a node it evaluates in place.

end Leander.Export_Wrappers;
