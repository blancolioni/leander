with Ada.Strings.Unbounded;
with Interfaces;

with Leander.Core.Types;
with Leander.Environment;
with Leander.Images;
with Leander.Scopes;
with Leander.Syntax.Expressions;

with Leander.Source;

package Leander.Parser is

   Parse_Error : exception;

   type Parse_Context is tagged private;

   procedure New_Environment
     (This : in out Parse_Context'Class;
      Env  : Leander.Environment.Reference);

   procedure Enter_Module
     (This : in out Parse_Context'Class;
      Env  : Leander.Environment.Reference);
   --  Parse in the loaded module Env from now on: in its environment, and
   --  with the scope table it was parsed with, so that an expression reads
   --  names as the module did -- its own name qualifying its own, for one
   --  (#221). When Env is not the current module of its name, there is no
   --  scope table, and qualified names are left as written.

   function Environment
     (This : Parse_Context'Class)
      return Leander.Environment.Reference;

   function Parse_Expression
     (Context : Parse_Context'Class;
      Expr    : String)
      return Leander.Syntax.Expressions.Reference;

   function Parse_Type
     (Context : Parse_Context'Class;
      Text    : String)
      return Leander.Core.Types.Reference;
   --  Text, a type with no context, as the context's module reads it: its
   --  synonyms expanded. Raises Compile_Error if Text is not a type.

   function Load_Module
     (Context     : in out Parse_Context'Class;
      Path        : String;
      From_Source : Boolean := False)
      return Leander.Environment.Reference;
   --  Load the module held in the source file Path. The module's own name
   --  comes from its header, not from the file name, so Path may sit
   --  anywhere; the file base name only has to match the header's last
   --  component.
   --
   --  A module with an image beside its source (Leander.Images.Image_Path),
   --  or else in the image cache (Leander.Images.Cached_Image_Path), is
   --  built from the image instead of compiled, if the image was
   --  written for the source as it is now and for the modules it imports
   --  as they are now (Module_Hash). Its environment then holds what the
   --  module declares but no bindings: its values are in the image, for
   --  each handle to read (Image_Of). With From_Source, the module is
   --  compiled from its source whatever image it has, as an image can
   --  only be written from a compiled module (#167).

   function Image_Of
     (Env : Leander.Environment.Reference)
      return String;
   --  The image Env was built from, or "" if it was compiled from its
   --  source, or is not the loaded module of its name.

   function Image_Of_Module (Name : String) return String;
   --  The image the loaded module Name was built from, or "" if it was
   --  compiled, or none is loaded.

   procedure Iterate_Compiled_Modules
     (Process : not null access procedure (Module, Source_Path : String));
   --  Call Process for each loaded module that was compiled from its
   --  source, rather than built from an image, and is up to date, with
   --  the full name of its source: the modules whose images an image
   --  cache doesn't have (Leander.Handles.Cache_Images). Process may load
   --  modules.

   function Module_Hash
     (Source_Path : String;
      Env         : Leander.Environment.Reference)
      return Interfaces.Unsigned_64;
   --  A hash of the contents of Source_Path, from which Env was loaded,
   --  and of every module Env imports, each hashed the same way. An image
   --  holds copies of the values its module reaches in other modules, so
   --  it is good only while all of them are as they were.

   function Module_Imports
     (Name : String)
      return Leander.Images.Import_Array;
   --  The import declarations of the module Name, as it was last loaded.

   procedure Forget_Module (Name : String);
   --  Forget the loaded module Name, so that the next load of it loads it
   --  again, from its image if it has one. Every loaded module that
   --  imported it is then out of date, and is loaded again too.

   function Load_Module_By_Name
     (Context  : in out Parse_Context'Class;
      Name     : String;
      From_Dir : String)
      return Leander.Environment.Reference;
   --  Load the module called Name (dotted, e.g. "Data.List"), resolving it
   --  to a source file via Resolve_Module_Path below. Returns null if no
   --  such file exists, or if Name is already being loaded further up the
   --  chain (an import cycle). It does not report either case itself: the
   --  caller is what holds the source location worth pointing at, which is
   --  the import declaration that asked for the module. Safe to call from
   --  inside a parse -- the caller's current environment is restored
   --  before returning.

   function Module_Is_Loading (Name : String) return Boolean;
   --  True when module Name is partway through its own parse, i.e. a
   --  request for it now closes an import cycle. Load_Module_By_Name
   --  returns null for this as it does for a module that does not exist;
   --  this is how a caller tells the two apart in its diagnostic.

   procedure Add_Include_Path (Dir : String);
   --  Append Dir to the directories searched for an imported module's
   --  source, after the importing file's own directory and before the
   --  installed module directory. Pushed from Leander.Driver, so that the
   --  parser needs no dependency on Leander.Command_Line.

   function Resolve_Module_Path
     (Name     : String;
      From_Dir : String)
      return String;
   --  The source file holding module Name, or "" if there is none. A
   --  source the host supplied for Name comes first, wherever From_Dir is
   --  (Leander.Sources, #280). Otherwise dots become directory
   --  separators, so "Data.List" is "Data/List.hs" under each searched
   --  directory in turn: From_Dir (when not ""), then each
   --  Add_Include_Path directory in order, then the installed modules
   --  directory. Exposed for testing the search order without loading.

   procedure Add_Fixity
     (Key           : String;
      Module        : String;
      Associativity : Natural;
      Priority      : Natural);
   --  Restore a single decoded operator fixity declaration, which Module
   --  made for the operator whose key is Key (Associativity: 0 = infixl,
   --  1 = infixr, 2 = infix; Priority: 0 .. 9), without parsing an
   --  "infixl"/"infixr"/"infix" declaration for it.

   type Fixity_Entry is
      record
         Operator      : Ada.Strings.Unbounded.Unbounded_String;
         Module        : Ada.Strings.Unbounded.Unbounded_String;
         Associativity : Natural;
         Priority      : Natural;
      end record;
   --  Operator is the key of the operator, such as "Prelude.+", and
   --  Module the module that declared its fixity (#164).

   type Fixity_Entry_Array is array (Positive range <>) of Fixity_Entry;

   function All_Fixities return Fixity_Entry_Array;
   --  Every operator fixity declaration registered so far, by any module.

   function Current_Source_Location return Leander.Source.Source_Location;

   function Operator_Priority
     (Context  : Parse_Context'Class;
      Operator : String)
      return Natural;
   --  The precedence the module Context parses gives Operator, as
   --  written: 9 if no fixity has been declared for it so far (Haskell
   --  2010, section 4.4.2).

private

   function Is_Alphanumeric_Identifier (Name : String) return Boolean;
   function Is_Symbolic_Identifier (Name : String) return Boolean;
   function Is_Constructor (Name : String) return Boolean;

   function At_Constructor return Boolean;
   function At_Variable return Boolean;

   function At_Name return Boolean;
   function At_Operator return Boolean;

   function At_Qualified_Operator return Boolean;
   --  Whether the tokens from the current one are a qualified operator
   --  (Haskell 2010, section 2.4; #165): a module name followed, with no
   --  space, by an operator, as in "M.+" or "Data.Map.!", or a qualified
   --  name in backticks, as in "`M.f`". At_Operator is false there: the
   --  lexer splits "M.+" into "M" and ".+".

   function Scan_Qualified_Operator return String
     with Pre => At_Qualified_Operator;
   --  Scan the operator At_Qualified_Operator found, and return it as
   --  written, without backticks: "M.+", "M.f".

   function Operator_Part (Name : String) return String;
   --  Name without its module qualifier, if it has one: "+" for "M.+",
   --  "f" for "M.f", and Name itself for "+" or ":+".

   function At_Constructor_Name return Boolean
   is (At_Name and then At_Constructor);

   function At_Variable_Name return Boolean
   is (At_Name and then At_Variable);

   function At_Constructor_Op return Boolean
   is (At_Operator and then At_Constructor);

   function At_Variable_Op return Boolean
   is (At_Operator and then At_Variable);

   function At_Identifier return Boolean
   is (At_Name or else At_Operator);

   function Get_Identifier return String
     with Pre => At_Name or else At_Operator;

   function Scan_Identifier return String
     with Pre => At_Identifier;

   function Scan_Qualified_Name return String
     with Pre => Tok_Is_Identifier;
   --  Consume a name that may carry a module qualifier and return it as
   --  written, qualifier included: "Data.Map.insert", "S.Square", "S.+".
   --
   --  A dot joins the run only when it is written with no space either
   --  side and the component before it looks like a module name, which is
   --  Haskell's own rule and is what leaves "f . g" and "f.g" as
   --  composition. The run cannot be classified before it is consumed --
   --  "A.B.c" is five tokens against three of usable lookahead -- so
   --  callers must decide what they have from the result, not from the
   --  token they started on.

   function Scope (This : Parse_Context'Class) return Leander.Scopes.Reference;
   procedure Set_Scope
     (This  : in out Parse_Context'Class;
      Scope : Leander.Scopes.Reference);

   function Resolve
     (This     : Parse_Context'Class;
      Written  : String;
      Space    : Leander.Scopes.Name_Space;
      Location : Leander.Source.Source_Location)
      return String;
   --  The name to use for Written, reported at Location if it cannot be
   --  resolved. Falls back to Written on failure so that one bad name
   --  does not derail the rest of the parse. Location is passed in rather
   --  than read from the lexer because the name has already been
   --  consumed by the time this is called, so the parser is sitting on
   --  whatever follows it.

   procedure Report
     (Location : Leander.Source.Source_Location;
      Message  : String);
   --  Report an error against a location captured earlier. Lexical.Error
   --  reads the current token, which is no use once a construct has been
   --  consumed, and raises outright at end of file: Tok_Column is 0
   --  there, outside Column_Number.

   function Scan_Dotted_Name return String
     with Pre => At_Name;
   --  Consume a maximal run of adjacent identifiers joined by dots and
   --  return it dotted, e.g. "Data.List". A dot only joins the run when
   --  it is written with no space either side, which is Haskell's own
   --  rule and is what keeps "f . g" composition. Whether a run that
   --  could also be composition should have been reassembled at all is
   --  the caller's decision: in a module header or an import declaration
   --  there is nothing else it could be.

   function Last_Name_Component (Name : String) return String;
   --  The part of a dotted name after its final dot, i.e. the name itself
   --  with any module qualifier removed.

   function Tok_Is_Identifier return Boolean;

   procedure Set_Module_Imports
     (Name    : String;
      Imports : Leander.Images.Import_Array);
   --  Record the import declarations of the module Name, for
   --  Module_Imports.
   --  Tok = Tok_Identifier, exposed so that Scan_Qualified_Name can state
   --  its precondition without the token type being visible here.

   type Parse_Context is tagged
      record
         Env   : Leander.Environment.Reference;
         Scope : Leander.Scopes.Reference;
      end record;

   function Scope (This : Parse_Context'Class) return Leander.Scopes.Reference
   is (This.Scope);

   function Environment
     (This : Parse_Context'Class)
      return Leander.Environment.Reference
   is (This.Env);

end Leander.Parser;
