private generic
   Element_Name : String;
   type Element_Type (<>) is private;
   with function At_Element return Boolean;
   with function Parse (Context : Parse_Context'Class) return Element_Type;
package Leander.Parser.Sequences is

   procedure Parse_Sequence
     (Context   : Parse_Context'Class;
      On_Parsed : not null access
        procedure (Element : Element_Type));
   --  A block of elements, "{ e; ...; e }", whether its braces and
   --  semicolons are written or implied by layout.

end Leander.Parser.Sequences;
