with Leander.Core.Predicates;
with Leander.Syntax.Qualified_Types;
with Leander.Syntax.Types;

package Leander.Parser.Types is

   function At_Atomic_Type return Boolean;

   function Parse_Atomic_Type
     (Context : Parse_Context'Class)
     return Leander.Syntax.Types.Reference;

   function Parse_Type_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Types.Reference;

   function Parse_Qualified_Type_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Qualified_Types.Reference;

   function Parse_Constraint
     (Context : Parse_Context'Class)
      return Leander.Core.Predicates.Predicate_Array;

   function Class_Ahead
     (Context : Parse_Context'Class;
      Start   : Natural)
      return Natural;
   --  When the tokens from Start ahead are a class in scope followed by a
   --  type variable, "Eq a" or "B.Pretty a" with the class named by a
   --  qualified name, the number of tokens they take; otherwise 0.  A
   --  qualified name arrives as several tokens, and must be recognised
   --  before any is consumed: the lexer cannot push one back (#209).

   function At_Context
     (Context : Parse_Context'Class)
      return Boolean;
   --  Whether a context starts here: a parenthesised one, or a single
   --  predicate followed by "=>".

end Leander.Parser.Types;
