with Leander.Syntax.Bindings;

private package Leander.Parser.Bindings is

   function At_Binding return Boolean;

   procedure Parse_Binding
     (Context : Parse_Context'Class;
      To      : Leander.Syntax.Bindings.Reference);

   procedure Parse_Binding_Block
     (Context : Parse_Context'Class;
      To      : Leander.Syntax.Bindings.Reference);
   --  A block of bindings, as after "let" or "where": "{ b; ...; b }",
   --  written or implied by layout.

end Leander.Parser.Bindings;
