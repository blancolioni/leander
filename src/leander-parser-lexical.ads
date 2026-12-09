with Leander.Parser.Tokens;            use Leander.Parser.Tokens;

private package Leander.Parser.Lexical is

   --  The parser's view of the token stream: the current token, a little
   --  lookahead, and diagnostics against the current token's position.
   --
   --  Sources nest -- a module's imports are loaded while its own file is
   --  still open -- so Open and Close keep a stack, and every query is
   --  about the innermost source. Each source is lexed in full by
   --  Leander.Parser.Lexer when it is opened, and any lexical errors are
   --  reported then.
   --
   --  Nothing here requires a source to be open: with none, Tok is
   --  Tok_End_Of_File and Error and Warning report without a position.
   --
   --  Layout (Haskell 2010, section 10.3; #191) is applied here, as the
   --  parser reads: the token stream has the braces and semicolons that
   --  layout implies, as Tok_Left_Brace, Tok_Semi and Tok_Right_Brace
   --  marked virtual. After "let", "where", "do" or "of" with no "{"
   --  after it, a block opens at the next token's column; a line starting
   --  at that column starts its next item, and one further left closes
   --  it. A module source that does not start with "module" or "{" is a
   --  block too. An explicit "{" opens a block that only "}" closes. At
   --  the end of the source, every implicit block is closed.
   --
   --  The rule that closes an implicit block wherever the next token could
   --  not continue it -- parse-error(t) -- needs the parser, which calls
   --  Close_Implicit_Block.

   type Token_Set is array (Positive range <>) of Token;

   function "+" (Left : Token_Set; Right : Token) return Token_Set
   is (Left & Right);

   function "<=" (Left : Token; Right : Token_Set) return Boolean
   is (for some T of Right => T = Left);

   procedure Open (Name : String);
   --  Open the module source file Name.

   procedure Open_String (Text : String);
   --  Open Text as a source, under the name "user input". It is an
   --  expression, so layout opens no block at its start.

   procedure Close;

   function Tok return Token;
   function Tok_Text return String;
   function Tok_Character_Value return Character;
   function Tok_Line return Natural;
   function Tok_Column return Natural;
   function Tok_Indent return Natural;
   function Tok_File_Name return String;

   function Next_Tok (Ahead : Positive := 1) return Token;
   function Tok_Text (Ahead : Natural) return String;
   function Tok_Line (Ahead : Natural) return Natural;
   function Tok_Column (Ahead : Natural) return Natural;

   procedure Scan;

   function Tok_Is_Virtual return Boolean;
   --  The current token is a brace or semicolon that layout implies.

   function Close_Implicit_Block return Boolean;
   --  Haskell 2010's parse-error(t): when the innermost block is implicit,
   --  close it before the current token, which becomes a virtual "}", and
   --  return True. Otherwise return False and change nothing.

   procedure Open_Block;
   --  Scan past the "{" that starts a block, explicit or implied, or
   --  report its absence.

   procedure Close_Block;
   --  Scan past the "}" that ends a block. When the current token is
   --  something else, an implicit block is closed before it, as
   --  parse-error(t) does; an explicit one is reported as missing its
   --  "}", and skipped to it.

   procedure Skip_Item;
   --  Skip to the ";" or "}" that ends the current item of a block,
   --  passing over any blocks nested in it, and stop there.

   procedure Expect
     (T          : Token;
      Skip_Up_To : Token_Set);
   --  If T is the current token, scan past it. Otherwise report it as
   --  missing and skip to T or anything in Skip_Up_To, scanning past T
   --  if that is where it stopped.

   procedure Expect
     (T          : Token;
      Skip_Up_To : Token);

   procedure Skip_To
     (Skip_To_And_Parse : Token_Set;
      Skip_To_And_Stop  : Token_Set);
   --  Skip to anything in either set, then scan past it if it was in
   --  Skip_To_And_Stop.

   procedure Error (Message : String);
   procedure Warning (Message : String);

end Leander.Parser.Lexical;
