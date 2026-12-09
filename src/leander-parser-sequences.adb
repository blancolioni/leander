with Leander.Parser.Tokens;            use Leander.Parser.Tokens;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;

package body Leander.Parser.Sequences is

   --------------------
   -- Parse_Sequence --
   --------------------

   procedure Parse_Sequence
     (Context   : Parse_Context'Class;
      On_Parsed : not null access
        procedure (Element : Element_Type))
   is
   begin
      --  Layout has made braces and semicolons of an indented block
      --  (Lexical), so a block is always "{ e; ...; e }". An empty item is
      --  allowed, as in "{ ; e }".
      Open_Block;
      loop
         while Tok = Tok_Semi loop
            Scan;
         end loop;
         exit when not At_Element;
         On_Parsed (Parse (Context));
         exit when Tok /= Tok_Semi;
      end loop;

      if Tok /= Tok_Right_Brace and then At_Element then
         Error ("missing ';' before this " & Element_Name);
      end if;
      Close_Block;
   end Parse_Sequence;

end Leander.Parser.Sequences;
