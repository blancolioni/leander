with Ada.Strings.Unbounded;

with Leander.Parser.Tokens;
with Leander.Syntax.Patterns;

private package Leander.Parser.Expressions is

   function At_Expression return Boolean;
   function At_Pattern return Boolean;

   function Parse_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference;

   type Guarded_RHS is
      record
         Expr        : Leander.Syntax.Expressions.Reference;
         Fallthrough : Ada.Strings.Unbounded.Unbounded_String;
      end record;
   --  Expr is the right-hand side.  Fallthrough names the free variable the
   --  guard chain falls out to when every guard fails; it is empty when the
   --  right-hand side is unguarded and so cannot fail.  The parser cannot
   --  know what a failed guard should do -- that depends on whether another
   --  equation follows -- so it leaves the name free and the owner of the
   --  equation list binds it: see Leander.Syntax.Bindings.Guards.

   function Parse_Guarded_RHS
     (Context   : Parse_Context'Class;
      Separator : Leander.Parser.Tokens.Token)
      return Guarded_RHS;
   --  Parse one right-hand side: either "Separator expr", or a sequence of
   --  "| g1, g2 Separator expr" guard arms.  Separator is Tok_Equal for a
   --  function equation and Tok_Right_Arrow for a case alternative.
   --
   --  Arms are consumed greedily, across line breaks: an arm on a line of
   --  its own is indented further than the item it belongs to, so layout
   --  puts no ";" before it.  Nothing else can begin with '|' here, so
   --  being greedy is safe.

   function Parse_Atomic_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference;

   function Parse_Atomic_Pattern
     (Context : Parse_Context'Class)
      return Leander.Syntax.Patterns.Reference;

   function Parse_Patterns
     (Context : Parse_Context'Class)
      return Leander.Syntax.Patterns.Reference_Array;

   type Associativity_Type is (Left, Right, None);
   type Priority_Range is range 0 .. 9;

   --  A fixity belongs to the operator it describes, not to how the
   --  operator is written (#164). So the table is keyed by the operator's
   --  key: what the module that declares it calls it to an importer, such
   --  as "Prelude.+". An operator is looked up through the scope of the
   --  module being parsed, so the fixity comes with the operator wherever
   --  an import brings it, qualified or not, and stays out wherever one
   --  doesn't. Two modules' operators of one name are two operators, and
   --  can have different fixities.

   procedure Add_Fixity
     (Context       : Parse_Context'Class;
      Operator      : String;
      Associativity : Associativity_Type;
      Priority      : Priority_Range);
   --  Record the fixity declaration the module Context parses makes for
   --  its own Operator.

   procedure Set_Fixity
     (Key           : String;
      Module        : String;
      Associativity : Associativity_Type;
      Priority      : Priority_Range);
   --  Record that Module declared the fixity of the operator whose key is
   --  Key, without the "redefinition" Warning -- for restoring a fixity
   --  decoded from a .skix image (see Leander.Parser.Add_Fixity), a
   --  context with no active lexer session for Warning to report a source
   --  location against.

   type Fixity_Info is
      record
         Operator      : Ada.Strings.Unbounded.Unbounded_String;
         Module        : Ada.Strings.Unbounded.Unbounded_String;
         Associativity : Associativity_Type;
         Priority      : Priority_Range;
      end record;
   --  Operator is the operator's key, and Module the module that declared
   --  its fixity.

   type Fixity_Info_Array is array (Positive range <>) of Fixity_Info;

   function All_Fixities return Fixity_Info_Array;
   --  Every operator fixity declaration registered so far, by any module.
   --  A module's image carries the ones it declared.

   function Priority_Of
     (Context  : Parse_Context'Class;
      Operator : String)
      return Natural;
   --  The precedence of Operator, as written in the module Context parses:
   --  9 if no fixity has been declared for it.

end Leander.Parser.Expressions;
