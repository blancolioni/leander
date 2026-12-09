with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Vectors;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Strings.Fixed.Hash;
with Ada.Text_IO;

with Leander.Names;
with Leander.Prelude_Names;
with Leander.Parser.Tokens;            use Leander.Parser.Tokens;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;

with Leander.Parser.Bindings;
with Leander.Parser.Sequences;
with Leander.Parser.Types;
with Leander.Scopes;
with Leander.Source;
with Leander.Syntax.Bindings;
with Leander.Syntax.Expressions;
with Leander.Syntax.Qualified_Types;

package body Leander.Parser.Expressions is

   function Prelude_Key (Name : String) return String
     renames Leander.Prelude_Names.Key;
   --  How the code this parser generates names a Prelude entity (#222).

   type Fixity_Record is
      record
         Associativity : Associativity_Type := Left;
         Priority      : Priority_Range := 9;
         Module        : Ada.Strings.Unbounded.Unbounded_String;
      end record;

   package Fixity_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Fixity_Record,
        Hash            => Ada.Strings.Fixed.Hash,
        Equivalent_Keys => "=");

   Fixities : Fixity_Maps.Map;
   --  The declared fixities, by the key of the operator each is for, and
   --  with the module that declared it.  An operator with no declaration
   --  is infixl 9 (Haskell 2010, section 4.4.2), but it is not entered
   --  here: this table is what a module image records as declared.

   function Fixity_Key
     (Context  : Parse_Context'Class;
      Operator : String)
      return String;
   --  The key of the operator the module Context parses means by
   --  Operator, as written: the one a qualifier names, the one an import
   --  brought in bare, or else the module's own.

   function Fixity_Of (Key : String) return Fixity_Record
   is (if Fixities.Contains (Key) then Fixities.Element (Key)
       elsif Key = ":" then (Right, 5, others => <>)
       else (others => <>));
   --  (:) is built-in syntax and cannot be given a fixity declaration,
   --  but the Report fixes it as infixr 5.

   function At_Infix_Operator return Boolean
   is (At_Operator or else At_Qualified_Operator);

   function Scan_Infix_Operator
     (Context : Parse_Context'Class)
      return String
     with Pre => At_Infix_Operator;
   --  Scan the operator at the current token: as written when it is
   --  unqualified, and resolved to its key when it is qualified, which is
   --  reported if it names nothing (#165).

   function Operator_Expression
     (Location : Source.Source_Location;
      Name     : String)
      return Leander.Syntax.Expressions.Reference;
   --  The operator Name, as Scan_Infix_Operator gave it: a constructor
   --  when the operator itself is one, whatever qualifies it.

   function At_Atomic_Expression return Boolean;

   function Parse_Infix_Expression
     (Context          : Parse_Context'Class;
      Left_Section     : Boolean;
      Section_Operator : out Ada.Strings.Unbounded.Unbounded_String)
      return Leander.Syntax.Expressions.Reference;
   --  An infix expression.  If Left_Section, an operator followed by ')'
   --  ends it as a left section (Haskell 2010, section 3.5): the result
   --  is the operand e of (e op), and Section_Operator is op.  Otherwise,
   --  or if there is no section, Section_Operator is empty.

   function Parse_Plain_Atomic_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference;
   --  An atomic expression without any record construction or update
   --  following it.

   function With_Signature
     (Context : Parse_Context'Class;
      Expr    : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference;
   --  Expr, or Expr with the signature that follows it: "e :: t" (Haskell
   --  2010, section 3.16; #196), which is "let { v :: t; v = e } in v"
   --  for a fresh v, so that the signature is checked as a declared
   --  binding's is.

   function Parse_Left_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference;

   type Statement_Type is
     (Expression_Statement,
      Binding_Statement,
      Let_Statement);

   type Statement_Record (Class : Statement_Type) is
      record
         Location : Leander.Source.Source_Location;
         case Class is
            when Expression_Statement =>
               Expression : Syntax.Expressions.Reference;
            when Binding_Statement =>
               Pattern    : Syntax.Patterns.Reference;
               Value      : Syntax.Expressions.Reference;
            when Let_Statement =>
               Bindings   : Syntax.Bindings.Reference;
         end case;
      end record;

   function Parse_Statement
     (Context : Parse_Context'Class)
      return Statement_Record;

   package Statement_Sequence_Parser is
     new Leander.Parser.Sequences
       (Element_Name => "statement",
        Element_Type => Statement_Record,
        At_Element   => At_Expression,
        Parse        => Parse_Statement);

   type Case_Alt_Record is
      record
         Pat : Leander.Syntax.Patterns.Reference;
         Exp : Leander.Syntax.Expressions.Reference;
         Fallthrough : Ada.Strings.Unbounded.Unbounded_String;
      end record;

   function Parse_Case_Alt (Context : Parse_Context'Class)
                            return Case_Alt_Record;

   package Expression_Vectors is
     new Ada.Containers.Vectors
       (Positive, Leander.Syntax.Expressions.Reference,
        Leander.Syntax.Expressions."=");

   function Make_If
     (Loc        : Source.Source_Location;
      Cond, T, F : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference;

   procedure Skip_Semi_Before (Keyword : Leander.Parser.Tokens.Token);
   --  Scan past a ";" directly before Keyword.

   function Parse_Guard_Arms
     (Context   : Parse_Context'Class;
      Separator : Leander.Parser.Tokens.Token;
      Fail      : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference;

   function At_Case_Alt return Boolean
   is (At_Atomic_Expression
       or else (At_Operator and then Tok_Text = "-"
                and then Next_Tok in Tok_Integer_Literal
                                   | Tok_Float_Literal));
   --  A case alternative starts with a pattern, which may be a negative
   --  literal (Haskell 2010, section 3.17; #205).

   package Case_Alt_Parser is
     new Leander.Parser.Sequences
       (Element_Name => "alt",
        Element_Type => Case_Alt_Record,
        At_Element   => At_Case_Alt,
        Parse        => Parse_Case_Alt);

   package Expression_Lists is
     new Ada.Containers.Doubly_Linked_Lists
       (Syntax.Expressions.Reference,
        Syntax.Expressions."=");

   function Call
     (F    : Syntax.Expressions.Reference;
      Args : Expression_Lists.List)
      return Syntax.Expressions.Reference;

   function Call
     (Name : String;
      Args : Expression_Lists.List)
      return Syntax.Expressions.Reference
   is (Call
       (Syntax.Expressions.Variable
          (Args.First_Element.Location, Prelude_Key (Name)),
          Args));

   ----------------
   -- Add_Fixity --
   ----------------

   procedure Add_Fixity
     (Context       : Parse_Context'Class;
      Operator      : String;
      Associativity : Associativity_Type;
      Priority      : Priority_Range)
   is
      use type Leander.Environment.Reference;
      Env : constant Leander.Environment.Reference := Context.Environment;
      Key : constant String :=
              (if Env = null then Operator else Env.Canonical_Name (Operator));
   begin
      if Fixities.Contains (Key) then
         Warning ("redefinition of operator " & Operator);
         Fixities.Delete (Key);
      end if;
      Fixities.Insert
        (Key,
         (Associativity, Priority,
          Ada.Strings.Unbounded.To_Unbounded_String
            (if Env = null then "" else Env.Name)));
   end Add_Fixity;

   -----------------
   -- Set_Fixity --
   -----------------

   procedure Set_Fixity
     (Key           : String;
      Module        : String;
      Associativity : Associativity_Type;
      Priority      : Priority_Range)
   is
   begin
      --  Unlike Add_Fixity, no "redefinition" Warning: this is called only
      --  to restore a fixity table decoded from a .skix image (see
      --  Leander.Parser.Add_Fixity), outside any active lexer session --
      --  Warning ultimately calls Tok_Line, which requires one -- and
      --  re-declaring the same operator here is expected/normal, not a
      --  source-level mistake worth flagging.
      if Fixities.Contains (Key) then
         Fixities.Delete (Key);
      end if;
      Fixities.Insert
        (Key,
         (Associativity, Priority,
          Ada.Strings.Unbounded.To_Unbounded_String (Module)));
   end Set_Fixity;

   -------------------
   -- All_Fixities --
   -------------------

   function All_Fixities return Fixity_Info_Array is
      Count : Natural := 0;
   begin
      for Position in Fixities.Iterate loop
         Count := Count + 1;
      end loop;

      return R : Fixity_Info_Array (1 .. Count) do
         declare
            J : Positive := 1;
         begin
            for Position in Fixities.Iterate loop
               R (J) :=
                 (Operator      =>
                    Ada.Strings.Unbounded.To_Unbounded_String
                      (Fixity_Maps.Key (Position)),
                  Module        => Fixity_Maps.Element (Position).Module,
                  Associativity => Fixity_Maps.Element (Position).Associativity,
                  Priority      => Fixity_Maps.Element (Position).Priority);
               J := J + 1;
            end loop;
         end;
      end return;
   end All_Fixities;

   ----------------
   -- Fixity_Key --
   ----------------

   function Fixity_Key
     (Context  : Parse_Context'Class;
      Operator : String)
      return String
   is
      use type Leander.Environment.Reference;
      use type Leander.Scopes.Reference;
      Env : constant Leander.Environment.Reference := Context.Environment;


   begin
      if Env = null then
         return Operator;
      elsif Leander.Scopes.Is_Qualified (Operator) then
         --  A qualified operator in an expression has been resolved to
         --  its key already, which is what the table holds.
         if Context.Scope = null or else Fixities.Contains (Operator) then
            return Operator;
         end if;

         --  Whatever is wrong with the name is reported where the name
         --  itself is resolved, not here as well.
         declare
            Name, Message : Ada.Strings.Unbounded.Unbounded_String;
         begin
            Context.Scope.Resolve
              (Operator,
               (if Is_Constructor (Operator_Part (Operator))
                then Leander.Scopes.Constructor_Space
                else Leander.Scopes.Value_Space),
               Name, Message);
            return Ada.Strings.Unbounded.To_String (Name);
         end;
      end if;

      declare
         Origin : constant String :=
                    Env.Origin (Operator, Leander.Environment.Value_Names);
      begin
         --  An origin other than the name itself is the one an import
         --  recorded; otherwise the operator is the module's own, or
         --  nobody's, and then has no declared fixity.
         return (if Origin /= Operator then Origin
                 else Env.Canonical_Name (Operator));
      end;
   end Fixity_Key;

   -------------------------
   -- Operator_Expression --
   -------------------------

   function Operator_Expression
     (Location : Source.Source_Location;
      Name     : String)
      return Leander.Syntax.Expressions.Reference
   is (if Is_Constructor (Operator_Part (Name))
       then Leander.Syntax.Expressions.Constructor (Location, Name)
       else Leander.Syntax.Expressions.Variable (Location, Name));

   -------------------------
   -- Scan_Infix_Operator --
   -------------------------

   function Scan_Infix_Operator
     (Context : Parse_Context'Class)
      return String
   is
   begin
      if At_Operator then
         return Scan_Identifier;
      end if;

      declare
         Loc     : constant Source.Source_Location :=
                     Current_Source_Location;
         Written : constant String := Scan_Qualified_Operator;
      begin
         return Context.Resolve
           (Written,
            (if Is_Constructor (Operator_Part (Written))
             then Leander.Scopes.Constructor_Space
             else Leander.Scopes.Value_Space),
            Loc);
      end;
   end Scan_Infix_Operator;

   --------------------------
   -- At_Atomic_Expression --
   --------------------------

   function At_Atomic_Expression return Boolean is
   begin
      --  "M.+" starts with a name, but is an operator.
      return (At_Name and then not At_Qualified_Operator)
        or else  Tok <= [Tok_Integer_Literal,
                         Tok_Character_Literal, Tok_Float_Literal,
                         Tok_String_Literal,
                         Tok_Left_Paren, Tok_Left_Bracket];
   end At_Atomic_Expression;

   -------------------
   -- At_Expression --
   -------------------

   function At_Expression return Boolean is
   begin
      return At_Atomic_Expression
        or else (At_Operator and then Tok_Text = "-")
        or else Tok <= [Tok_Lambda, Tok_Let, Tok_Do, Tok_Case, Tok_If];
   end At_Expression;

   ----------------
   -- At_Pattern --
   ----------------

   function At_Pattern return Boolean is
   begin
      return At_Atomic_Expression;
   end At_Pattern;

   ----------
   -- Call --
   ----------

   function Call
     (F    : Syntax.Expressions.Reference;
      Args : Expression_Lists.List)
      return Syntax.Expressions.Reference
   is
      X : Syntax.Expressions.Reference := F;
   begin
      for Arg of Args loop
         X := Syntax.Expressions.Application
           (Arg.Location, X, Arg);
      end loop;
      return X;
   end Call;

   -----------------------------
   -- Parse_Atomic_Expression --
   -----------------------------

   function Parse_Atomic_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference
   is
      use Leander.Syntax.Expressions;
      Result : Reference := Parse_Plain_Atomic_Expression (Context);
   begin
      --  var@apat, an as-pattern (Haskell 2010, section 3.17; #186).  '@'
      --  is reserved, so it can be nothing else.
      if Tok = Tok_Identifier and then Tok_Text = "@" then
         declare
            Name : constant String := Head_Variable (Result);
         begin
            if Name = "" or else Arguments (Result)'Length > 0 then
               Error ("expected a variable before '@'");
            end if;
            Scan;
            return As_Pattern
              (Result.Location, Name, Parse_Atomic_Expression (Context));
         end;
      end if;

      --  aexp { fbind, ... }: record construction when aexp is a
      --  constructor, otherwise record update (Haskell 2010, sections
      --  3.15.2 and 3.15.3).  It binds more tightly than application, and
      --  may be repeated.
      while Tok = Tok_Left_Brace loop
         declare
            package Field_Vectors is
              new Ada.Containers.Vectors (Positive, Field_Expression);
            Loc    : constant Source.Source_Location :=
                       Current_Source_Location;
            Fields : Field_Vectors.Vector;
         begin
            Scan;
            while Tok /= Tok_Right_Brace loop
               if Tok /= Tok_Identifier
                 or else not Is_Alphanumeric_Identifier (Tok_Text)
               then
                  Error ("expected a field name");
                  raise Parse_Error;
               end if;

               declare
                  Label_Loc : constant Source.Source_Location :=
                                Current_Source_Location;
                  Written   : constant String := Scan_Qualified_Name;
               begin
                  if Is_Constructor (Last_Name_Component (Written)) then
                     Error ("expected a field name");
                     raise Parse_Error;
                  end if;

                  declare
                     --  A label may be qualified, as in "G.px": resolved,
                     --  it keeps the module's name, which an update needs
                     --  to name the type's constructors.
                     Label : constant Leander.Names.Leander_Name :=
                               Leander.Names.To_Leander_Name
                                 (Context.Resolve
                                    (Written, Leander.Scopes.Value_Space,
                                     Label_Loc));
                  begin
                     if Tok /= Tok_Equal then
                        Error ("expected '='");
                        raise Parse_Error;
                     end if;
                     Scan;
                     Fields.Append
                       (Field_Expression'
                          (Label => Label,
                           Value => Parse_Expression (Context)));
                  end;
               end;
               exit when Tok /= Tok_Comma;
               Scan;
            end loop;

            if Tok = Tok_Right_Brace then
               Scan;
            else
               Error ("missing '}'");
               raise Parse_Error;
            end if;

            declare
               Con_Name : constant String := Constructor_Name (Result);
               Field_Array : constant Field_Expression_Array :=
                               [for Field of Fields => Field];
            begin
               if Con_Name /= "" then
                  Result := Record_Construction
                    (Loc, Con_Name, Field_Array, Context.Environment);
               elsif Field_Array'Length = 0 then
                  Error ("a record update needs at least one field");
               else
                  Result := Record_Update
                    (Loc, Result, Field_Array, Context.Environment);
               end if;
            end;
         end;
      end loop;
      return Result;
   end Parse_Atomic_Expression;

   -----------------------------------
   -- Parse_Plain_Atomic_Expression --
   -----------------------------------

   function Parse_Plain_Atomic_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Expressions.Reference
   is
      use Leander.Syntax.Expressions;
      Loc : constant Source.Source_Location := Current_Source_Location;

      function Parse_Rest_Of_List
        return Leander.Syntax.Expressions.Reference
        with Pre => At_Expression;

      function Parse_Qualifiers
        (Element : Leander.Syntax.Expressions.Reference)
         return Leander.Syntax.Expressions.Reference;
      --  The qualifiers of a list comprehension, from just after the '|'
      --  or a ',' to the closing ']', translated as Haskell 2010 section
      --  3.11 does:
      --
      --    [e | True]         = [e]
      --    [e | b, Q]         = if b then [e | Q] else []
      --    [e | p <- l, Q]    = let ok p = [e | Q]; ok _ = []
      --                         in concatMap ok l
      --    [e | let decls, Q] = let decls in [e | Q]
      --
      --  A qualifier is parsed as a do-statement is: a guard is an
      --  expression statement, a generator a binding statement.

      ----------------------
      -- Parse_Qualifiers --
      ----------------------

      function Parse_Qualifiers
        (Element : Leander.Syntax.Expressions.Reference)
         return Leander.Syntax.Expressions.Reference
      is
         Loc : constant Source.Source_Location := Current_Source_Location;
      begin
         if Tok /= Tok_Let and then not At_Expression then
            Error ("expected a qualifier");
            raise Parse_Error;
         end if;

         declare
            Qualifier : constant Statement_Record :=
                          Parse_Statement (Context);
            Nil       : constant Reference := Constructor (Loc, "[]");

            function Rest return Reference;

            ----------
            -- Rest --
            ----------

            function Rest return Reference is
            begin
               if Tok = Tok_Comma then
                  Scan;
                  return Parse_Qualifiers (Element);
               end if;

               if Tok = Tok_Right_Bracket then
                  Scan;
               else
                  Error ("missing ']'");
               end if;

               return Syntax.Expressions.Application
                 (Element.Location,
                  Syntax.Expressions.Application
                    (Element.Location,
                     Constructor (Element.Location, ":"),
                     Element),
                  Constructor (Element.Location, "[]"));
            end Rest;

            Tail : constant Reference := Rest;
         begin
            case Qualifier.Class is
               when Expression_Statement =>
                  return Make_If
                    (Qualifier.Location, Qualifier.Expression, Tail, Nil);

               when Let_Statement =>
                  return Syntax.Expressions.Let
                    (Qualifier.Location, Qualifier.Bindings, Tail);

               when Binding_Statement =>
                  if Qualifier.Pattern.Is_Variable then
                     --  A lambda, as for a do-statement: it keeps the
                     --  rest monomorphic where it is used.
                     return Call
                       ("concatMap",
                        [Syntax.Expressions.Lambda
                           (Qualifier.Location, Qualifier.Pattern, Tail),
                         Qualifier.Value]);
                  end if;

                  --  An element that does not match the pattern is
                  --  skipped.  The name is fresh because qualifiers nest.
                  declare
                     Ok : constant String :=
                            Leander.Names.To_String
                              (Leander.Names.New_Name);
                     Bs : constant Syntax.Bindings.Reference :=
                            Syntax.Bindings.Empty (Monomorphic => True);
                  begin
                     Bs.Add_Binding
                       (Qualifier.Location, Ok, [Qualifier.Pattern], Tail);
                     Bs.Add_Binding
                       (Qualifier.Location, Ok,
                        [Syntax.Patterns.Wildcard (Qualifier.Location)],
                        Nil);
                     return Syntax.Expressions.Let
                       (Qualifier.Location, Bs,
                        Call
                          ("concatMap",
                           [Variable (Qualifier.Location, Ok),
                            Qualifier.Value]));
                  end;
            end case;
         end;
      end Parse_Qualifiers;

      function Parse_Rest_Of_Tuple
        (First : Leander.Syntax.Expressions.Reference)
         return Leander.Syntax.Expressions.Reference;

      ------------------------
      -- Parse_Rest_Of_List --
      ------------------------

      function Parse_Rest_Of_List
        return Leander.Syntax.Expressions.Reference
      is
         Loc : constant Source.Source_Location := Current_Source_Location;
         X   : constant Reference := Parse_Expression (Context);
         XS  : Expression_Lists.List;
      begin
         if Tok = Tok_Vertical_Bar then
            Scan;
            return Parse_Qualifiers (X);
         elsif Tok = Tok_Dot_Dot then
            Scan;
            if Tok = Tok_Right_Bracket then
               Scan;
               return Call ("enumFrom", [X]);
            elsif At_Expression then
               declare
                  Y : constant Reference := Parse_Expression (Context);
               begin
                  if Tok = Tok_Right_Bracket then
                     Scan;
                  else
                     Error ("missing ']'");
                  end if;
                  return Call ("enumFromTo", [X, Y]);
               end;
            else
               Error ("syntax error in list expression");
               return X;
            end if;
         elsif Tok = Tok_Comma then
            Scan;

            if not At_Expression then
               Error ("expected an expression");
               return X;
            end if;

            declare
               Y : constant Reference := Parse_Expression (Context);
               Z : Reference;
            begin
               if Tok = Tok_Comma or else Tok = Tok_Right_Bracket then
                  Xs.Append (X);
                  Xs.Append (Y);
                  while Tok = Tok_Comma loop
                     Scan;
                     Z := Parse_Expression (Context);
                     Xs.Append (Z);
                  end loop;
                  declare
                     List : Reference :=
                              Constructor
                                (Current_Source_Location, "[]");
                  begin
                     for Element of reverse Xs loop
                        List :=
                          Syntax.Expressions.Application
                            (Element.Location,
                             Syntax.Expressions.Application
                               (Loc,
                                Constructor (Element.Location, ":"),
                                Element),
                             List);
                     end loop;
                     if Tok = Tok_Right_Bracket then
                        Scan;
                     else
                        Error ("expected ']'");
                     end if;
                     return List;
                  end;
               elsif Tok = Tok_Dot_Dot then
                  Scan;
                  if Tok = Tok_Right_Bracket then
                     Scan;
                     return Call ("enumFromThen", [X, Y]);
                  end if;

                  declare
                     Z : constant Reference := Parse_Expression (Context);
                  begin
                     if Tok = Tok_Right_Bracket then
                        Scan;
                     else
                        Error ("expected ']'");
                     end if;
                     return Call ("enumFromThenTo",
                                  [X, Y, Z]);
                  end;
               else
                  Error ("expected ',', '..', or ']'");
                  return X;
               end if;
            end;
         elsif Tok = Tok_Right_Bracket then
            Scan;

            --  Built from the constructor, as the longer lists are, so that
            --  [p] also reads as a pattern (issue #109).
            return Syntax.Expressions.Application
              (X.Location,
               Syntax.Expressions.Application
                 (X.Location, Constructor (X.Location, ":"), X),
               Constructor (X.Location, "[]"));
         else
            Error ("missing list element");
            while Tok /= Tok_Right_Bracket
              and then Tok /= Tok_End_Of_File
            loop
               Scan;
            end loop;
            if Tok = Tok_Right_Bracket then
               Scan;
            end if;
            return X;
         end if;
      end Parse_Rest_Of_List;

      -------------------------
      -- Parse_Rest_Of_Tuple --
      -------------------------

      function Parse_Rest_Of_Tuple
        (First : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference
      is

         function Go return Leander.Syntax.Expressions.Reference_Array;

         --------
         -- Go --
         --------

         function Go return Leander.Syntax.Expressions.Reference_Array is
         begin
            if Tok = Tok_Comma then
               Scan;
               declare
                  T : constant Reference := Parse_Expression (Context);
               begin
                  return T & Go;
               end;
            else
               if Tok = Tok_Right_Paren then
                  Scan;
               else
                  Error ("missing ')'");
               end if;
               return [];
            end if;
         end Go;

         Ts     : constant Reference_Array := Go;
         Count  : constant Positive := Ts'Length;
         Commas : constant String (1 .. Count) := [others => ','];
         Con    : constant String := '(' & Commas & ')';
         T      : Reference :=
                    Application
                      (First.Location, Constructor (First.Location, Con), First);
      begin
         for Item of Ts loop
            T := Application (Item.Location, T, Item);
         end loop;
         return T;
      end Parse_Rest_Of_Tuple;

   begin
      if Tok = Tok_Identifier and then Is_Alphanumeric_Identifier (Tok_Text)
      then
         --  Consume, then classify. "A.B.c" is five tokens against three
         --  of usable lookahead, and At_Constructor would read only the
         --  first component -- so a qualified name has to be assembled
         --  before anything can be decided about it.
         declare
            Written : constant String := Scan_Qualified_Name;
            Simple  : constant String := Last_Name_Component (Written);
         begin
            if Is_Constructor (Simple) then
               return Con : constant Reference :=
                 Constructor
                   (Loc,
                    Context.Resolve
                      (Written, Leander.Scopes.Constructor_Space, Loc));
            else
               return Var : constant Reference :=
                 Variable
                   (Loc,
                    Context.Resolve
                      (Written, Leander.Scopes.Value_Space, Loc));
            end if;
         end;
      elsif At_Variable_Name then
         return Var : constant Reference :=
           Variable (Loc, Scan_Identifier);
      elsif At_Constructor_Name then
         return Con : constant Reference :=
           Constructor (Loc, Scan_Identifier);
      elsif Tok = Tok_Integer_Literal then
         return Lit : constant Reference :=
           Integer_Literal (Loc, Tok_Text)
         do
            Scan;
         end return;
      elsif Tok = Tok_Float_Literal then
         return Lit : constant Reference :=
           Float_Literal (Loc, Tok_Text)
         do
            Scan;
         end return;
      elsif Tok = Tok_Character_Literal then
         return Lit : constant Reference :=
           Character_Literal (Loc, Character'Pos (Tok_Character_Value))
         do
            Scan;
         end return;
      elsif Tok = Tok_String_Literal then
         return Lit : constant Reference :=
           String_Literal (Loc, Tok_Text)
         do
            Scan;
         end return;
      elsif Tok = Tok_Left_Paren then
         Scan;
         if Tok = Tok_Right_Paren then
            Scan;
            return Constructor (Loc, "()");
         end if;

         --  A tuple constructor on its own: (,), (,,), ...
         if Tok = Tok_Comma then
            declare
               Commas : Natural := 0;
            begin
               while Tok = Tok_Comma loop
                  Commas := Commas + 1;
                  Scan;
               end loop;
               if Tok = Tok_Right_Paren then
                  Scan;
               else
                  Error ("expected ')'");
               end if;
               return Constructor
                 (Loc, "(" & (1 .. Commas => ',') & ")");
            end;
         end if;

         --  "(- e)" is a negation, not a right section (section 3.5):
         --  only "(-)" is the operator.
         if At_Infix_Operator
           and then not (At_Operator and then Tok_Text = "-"
                         and then Next_Tok /= Tok_Right_Paren)
         then
            declare
               Qualified : constant Boolean := not At_Operator;
               Name      : constant String := Scan_Infix_Operator (Context);

               function Op return Reference
               is (if Qualified then Operator_Expression (Loc, Name)
                   else Variable (Loc, Name));
               --  A qualified operator is a constructor when the operator
               --  itself is one.

            begin
               if Tok = Tok_Right_Paren then
                  Scan;
                  return Op;
               elsif At_Expression then
                  declare
                     E : constant Reference := Parse_Expression (Context);
                  begin
                     if Tok = Tok_Right_Paren then
                        Scan;
                        declare
                           X : constant String := "$x";
                        begin
                           return Leander.Syntax.Expressions.Lambda
                             (Loc,
                              Syntax.Patterns.Variable (Loc, X),
                              Syntax.Expressions.Application
                                (Loc,
                                 Syntax.Expressions.Application
                                   (Loc, Op, Syntax.Expressions.Variable
                                                (Loc, X)),
                                 E));
                        end;
                     else
                        Error ("expected ')'");
                        return E;
                     end if;
                  end;
               else
                  Error ("syntax error in operator section");
                  return Op;
               end if;
            end;
         end if;

         declare
            Section : Ada.Strings.Unbounded.Unbounded_String;
            First   : constant Reference :=
                        Parse_Infix_Expression (Context, True, Section);
         begin
            if Ada.Strings.Unbounded.Length (Section) > 0 then
               --  (e op) is (op) e.
               Scan;   --  past ')'
               declare
                  Name : constant String :=
                           Ada.Strings.Unbounded.To_String (Section);
               begin
                  return Application
                    (Loc, Operator_Expression (Loc, Name), First);
               end;
            end if;

            declare
               Item : constant Reference := With_Signature (Context, First);
            begin
               if Tok = Tok_Right_Paren then
                  Scan;
                  return Item;
               elsif Tok = Tok_Comma then
                  return Parse_Rest_Of_Tuple (Item);
               else
                  Error ("expected ')'");
                  return Item;
               end if;
            end;
         end;
      elsif Tok = Tok_Left_Bracket then
         Scan;
         if Tok = Tok_Right_Bracket then
            Scan;
            return Constructor (Loc, "[]");
         elsif At_Expression then
            return Parse_Rest_Of_List;
         else
            Error ("missing list");
            return Constructor (Loc, "[]");
         end if;
      else
         Error ("expected an atomic expression");
         raise Parse_Error;
      end if;
   end Parse_Plain_Atomic_Expression;

   --------------------------
   -- Parse_Atomic_Pattern --
   --------------------------

   function Parse_Atomic_Pattern
     (Context : Parse_Context'Class)
   return Leander.Syntax.Patterns.Reference
   is
      Expr : constant Syntax.Expressions.Reference :=
               Parse_Atomic_Expression (Context);
      Pat  : constant Syntax.Patterns.Reference := Expr.To_Pattern;
   begin
      return Pat;
   end Parse_Atomic_Pattern;

   ----------------------
   -- Skip_Semi_Before --
   ----------------------

   procedure Skip_Semi_Before (Keyword : Leander.Parser.Tokens.Token) is
   begin
      --  "if e; then e; else e" (Haskell 2010, section 3.6): in a do
      --  block, layout puts a ";" before a "then" or "else" written at
      --  the column of the statements.
      if Tok = Tok_Semi and then Next_Tok = Keyword then
         Scan;
      end if;
   end Skip_Semi_Before;

   -------------
   -- Make_If --
   -------------

   function Make_If
     (Loc        : Source.Source_Location;
      Cond, T, F : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference
   is
      Fn : constant String :=
             Leander.Names.To_String (Leander.Names.New_Name);
      Bs : constant Leander.Syntax.Bindings.Reference :=
             Leander.Syntax.Bindings.Empty (Monomorphic => True);
   begin
      --  There is no conditional in the core IR.  A Bool is Scott-encoded,
      --  so choosing between two branches is exactly matching on it: build
      --  a two-equation binding on True/False and apply it to the
      --  condition.  Monomorphic, because the group is synthesised and
      --  applied at exactly one site -- generalising it would strand any
      --  class constraint the condition raises.
      Bs.Add_Binding
        (Loc, Fn,
         [Syntax.Patterns.Constructor (Loc, Prelude_Key ("True"), [])], T);
      Bs.Add_Binding
        (Loc, Fn,
         [Syntax.Patterns.Constructor (Loc, Prelude_Key ("False"), [])], F);
      return Syntax.Expressions.Let
        (Loc, Bs,
         Leander.Syntax.Expressions.Application
           (Loc,
            Leander.Syntax.Expressions.Variable (Loc, Fn),
            Cond));
   end Make_If;

   ---------------------
   -- Parse_Guard_Arms --
   ---------------------

   function Parse_Guard_Arms
     (Context   : Parse_Context'Class;
      Separator : Leander.Parser.Tokens.Token;
      Fail      : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference
   is
      Loc     : constant Source.Source_Location := Current_Source_Location;
      Guards  : Expression_Vectors.Vector;
      Arm     : Leander.Syntax.Expressions.Reference;
      Rest    : Leander.Syntax.Expressions.Reference;
      Cond    : Leander.Syntax.Expressions.Reference;
   begin
      Scan;   --  past '|'

      loop
         Guards.Append (Parse_Expression (Context));
         exit when Tok /= Tok_Comma;
         Scan;
      end loop;

      Expect (Separator, [Tok_Identifier]);
      Arm := Parse_Expression (Context);

      --  This arm's guards failing means trying the next arm, and the last
      --  arm's failing means falling out of the equation altogether.
      if Tok = Tok_Vertical_Bar then
         Rest := Parse_Guard_Arms (Context, Separator, Fail);
      else
         Rest := Fail;
      end if;

      --  Comma-separated guards conjoin.  Fold them into one condition
      --  rather than nesting the arm inside each, so that Rest -- which
      --  can be the whole remaining chain -- is mentioned exactly once
      --  instead of once per guard.  'if g then h else False' is 'g && h',
      --  without needing the Prelude's (&&).
      Cond := Guards.Last_Element;
      for I in reverse 1 .. Guards.Last_Index - 1 loop
         Cond := Make_If
           (Loc, Guards (I), Cond,
            Syntax.Expressions.Constructor (Loc, Prelude_Key ("False")));
      end loop;

      return Make_If (Loc, Cond, Arm, Rest);
   end Parse_Guard_Arms;

   -----------------------
   -- Parse_Guarded_RHS --
   -----------------------

   function Parse_Guarded_RHS
     (Context   : Parse_Context'Class;
      Separator : Leander.Parser.Tokens.Token)
      return Guarded_RHS
   is
      Loc : constant Source.Source_Location := Current_Source_Location;
   begin
      if Tok /= Tok_Vertical_Bar then
         Expect (Separator, [Tok_Identifier]);
         return (Expr        => Parse_Expression (Context),
                 Fallthrough => Ada.Strings.Unbounded.Null_Unbounded_String);
      end if;

      declare
         Fail : constant String :=
                  Leander.Names.To_String (Leander.Names.New_Name);
      begin
         return (Expr        =>
                   Parse_Guard_Arms
                     (Context, Separator,
                      Syntax.Expressions.Variable (Loc, Fail)),
                 Fallthrough =>
                   Ada.Strings.Unbounded.To_Unbounded_String (Fail));
      end;
   end Parse_Guarded_RHS;

   --------------------
   -- Parse_Case_Alt --
   --------------------

   function Parse_Case_Alt
     (Context : Parse_Context'Class)
   return Case_Alt_Record
   is
      Pat : constant Leander.Syntax.Patterns.Reference :=
              Parse_Expression (Context).To_Pattern;
   begin
      --  Parse_Expression stops cleanly at '|': a lone bar lexes as
      --  Tok_Vertical_Bar, not as the symbolic identifier At_Operator
      --  requires, so the pattern above never swallows a guard.
      declare
         RHS  : constant Guarded_RHS :=
                  Parse_Guarded_RHS (Context, Tok_Right_Arrow);
         Expr : Leander.Syntax.Expressions.Reference := RHS.Expr;
      begin
         --  "where" scopes over the alternative, guards included, and
         --  sees the variables its pattern binds (Haskell 2010, section
         --  3.13; #187), as it does for an equation.
         if Tok = Tok_Where then
            declare
               Loc : constant Source.Source_Location :=
                       Current_Source_Location;
               Bs  : constant Leander.Syntax.Bindings.Reference :=
                       Leander.Syntax.Bindings.Empty;
            begin
               Scan;
               Leander.Parser.Bindings.Parse_Binding_Block (Context, Bs);
               Expr := Leander.Syntax.Expressions.Let (Loc, Bs, Expr);
            end;
         end if;
         return (Pat, Expr, RHS.Fallthrough);
      end;
   end Parse_Case_Alt;

   ----------------------
   -- Parse_Expression --
   ----------------------

   function Parse_Expression
     (Context : Parse_Context'Class)
   return Leander.Syntax.Expressions.Reference
   is
      Section : Ada.Strings.Unbounded.Unbounded_String;
   begin
      return With_Signature
        (Context, Parse_Infix_Expression (Context, False, Section));
   end Parse_Expression;

   ----------------------------
   -- Parse_Infix_Expression --
   ----------------------------

   function Parse_Infix_Expression
     (Context          : Parse_Context'Class;
      Left_Section     : Boolean;
      Section_Operator : out Ada.Strings.Unbounded.Unbounded_String)
      return Leander.Syntax.Expressions.Reference
   is
      use Leander.Syntax.Expressions;

      package Expression_Stacks is
        new Ada.Containers.Doubly_Linked_Lists (Syntax.Expressions.Reference);

      package Operator_Stacks is
        new Ada.Containers.Indefinite_Doubly_Linked_Lists (String);

      Operator_Stack : Operator_Stacks.List;
      Value_Stack    : Expression_Stacks.List;

      Negation : constant String := "-prefix";
      --  Prefix minus on the operator stack (Haskell 2010, section 3.4;
      --  #205). It is no operator's name: no operator starts with "-"
      --  and goes on with a letter.

      function Fixity (Op_Name : String) return Fixity_Record
      is (if Op_Name = Negation
          then (Associativity => Left, Priority => 6, Module => <>)
          else Fixity_Of (Fixity_Key (Context, Op_Name)));
      --  Negation has the fixity of infix minus, which section 3.4 gives
      --  it whatever the Prelude's "-" has been given.

      procedure Push_Operand;
      --  An operand, with the prefix minus before it if there is one.

      procedure Pop_Operator;

      procedure Push_Operator
        (Op_Name : String);

      procedure Push_Value (Value : Syntax.Expressions.Reference);
      function Pop_Value return Syntax.Expressions.Reference;

      ------------------
      -- Pop_Operator --
      ------------------

      procedure Pop_Operator is
         Op_Name  : constant String := Operator_Stack.Last_Element;
         Right    : constant Reference := Pop_Value;
      begin
         Operator_Stack.Delete_Last;

         if Op_Name = Negation then
            declare
               Literal : constant Reference := Right.Negated_Literal;
            begin
               Push_Value
                 (if Literal /= null then Literal
                  else Call ("negate", [Right]));
            end;
            return;
         end if;

         declare
            Left     : constant Reference := Pop_Value;
            Operator : constant Reference :=
                         Operator_Expression (Left.Location, Op_Name);
         begin
            Push_Value (Application
                        (Left.Location,
                           Application
                             (Left.Location, Operator, Left), Right));
         end;
      end Pop_Operator;

      ---------------
      -- Pop_Value --
      ---------------

      function Pop_Value return Syntax.Expressions.Reference is
      begin
         if Value_Stack.Is_Empty then
            raise Parse_Error;
         end if;

         return V : constant Reference := Value_Stack.Last_Element do
            Value_Stack.Delete_Last;
         end return;
      end Pop_Value;

      -------------------
      -- Push_Operator --
      -------------------

      procedure Push_Operator
        (Op_Name : String)
      is
         Op_Fixity : constant Fixity_Record := Fixity (Op_Name);
      begin

         while not Operator_Stack.Is_Empty loop
            declare
               Top        : constant String :=
                              Operator_Stack.Last_Element;
               Top_Fixity : constant Fixity_Record := Fixity (Top);
               Pop        : Boolean;
            begin
               Pop :=
                 (Op_Fixity.Associativity = Left
                  and then Op_Fixity.Priority <= Top_Fixity.Priority)
                 or else (Op_Fixity.Associativity /= Left
                          and then Op_Fixity.Priority < Top_Fixity.Priority);

               if Pop then
                  Pop_Operator;
               else
                  exit;
               end if;
            end;
         end loop;

         Operator_Stack.Append (Op_Name);
      end Push_Operator;

      ------------------
      -- Push_Operand --
      ------------------

      procedure Push_Operand is
      begin
         if At_Operator and then Tok_Text = "-" then
            --  Section 10.6: a negation may follow only an operator that
            --  binds less tightly than it, so "a * - b" and "a + - b"
            --  need parentheses, as "a * (- b)".
            if not Operator_Stack.Is_Empty
              and then Fixity (Operator_Stack.Last_Element).Priority >= 6
            then
               Error ("a negation can't follow '"
                      & (if Operator_Stack.Last_Element = Negation
                         then "-" else Operator_Stack.Last_Element)
                      & "' unless it is in parentheses");
            end if;
            Scan;
            Operator_Stack.Append (Negation);
         end if;

         Push_Value (Parse_Left_Expression (Context));
      end Push_Operand;

      ----------------
      -- Push_Value --
      ----------------

      procedure Push_Value (Value : Syntax.Expressions.Reference) is
      begin
         Value_Stack.Append (Value);
      end Push_Value;

   begin

      Section_Operator := Ada.Strings.Unbounded.Null_Unbounded_String;

      Push_Operand;

      while At_Infix_Operator loop
         declare
            Name     : constant String := Scan_Infix_Operator (Context);
         begin
            Push_Operator (Name);

            if Left_Section and then Tok = Tok_Right_Paren then
               --  (e op) is legal only if e op x parses as (e) op x:
               --  pushing op must have reduced every operator in e.
               if Natural (Operator_Stack.Length) > 1 then
                  Error ("the operand of a section with '" & Name
                         & "' must bind more tightly than it");
               end if;
               Operator_Stack.Delete_Last;
               Section_Operator :=
                 Ada.Strings.Unbounded.To_Unbounded_String (Name);
               exit;
            end if;

            Push_Operand;
         end;
      end loop;

      while not Operator_Stack.Is_Empty loop
         Pop_Operator;
      end loop;

      return Value_Stack.First_Element;
   end Parse_Infix_Expression;

   ---------------------------
   -- Parse_Left_Expression --
   ---------------------------

   function Parse_Left_Expression
     (Context : Parse_Context'Class)
   return Leander.Syntax.Expressions.Reference
   is
   begin
      if At_Atomic_Expression then
         declare
            Expr    : Leander.Syntax.Expressions.Reference :=
                        Parse_Atomic_Expression (Context);
         begin
            while At_Atomic_Expression loop
               declare
                  Loc : constant Source.Source_Location :=
                          Current_Source_Location;
               begin
                  Expr :=
                    Syntax.Expressions.Application
                      (Loc,
                       Expr,
                       Parse_Atomic_Expression (Context));
               end;
            end loop;
            return Expr;
         end;
      elsif Tok = Tok_Lambda then
         Scan;
         declare
            use type Syntax.Patterns.Reference_Array;

            Loc  : constant Source.Source_Location :=
                     Current_Source_Location;

            function Parse_Patterns return Syntax.Patterns.Reference_Array;
            --  The atomic patterns up to the arrow.

            --------------------
            -- Parse_Patterns --
            --------------------

            function Parse_Patterns return Syntax.Patterns.Reference_Array
            is
            begin
               if Tok = Tok_Right_Arrow or else not At_Pattern then
                  return [];
               end if;

               declare
                  Pat : constant Syntax.Patterns.Reference :=
                          Parse_Atomic_Pattern (Context);
               begin
                  return Pat & Parse_Patterns;
               end;
            end Parse_Patterns;

            Parsed : constant Syntax.Patterns.Reference_Array :=
                       Parse_Patterns;
            Pats   : constant Syntax.Patterns.Reference_Array :=
                       (if Parsed'Length > 0 then Parsed
                        else [Syntax.Patterns.Wildcard (Loc)]);
         begin
            if Parsed'Length = 0 then
               Error ("missing lambda variable");
            end if;

            if Tok = Tok_Right_Arrow then
               Scan;
            else
               Error ("missing ->");
            end if;

            declare
               Expr : constant Leander.Syntax.Expressions.Reference :=
                        Parse_Expression (Context);
            begin
               if (for all Pat of Pats => Pat.Is_Variable) then

                  --  \x1 .. xn -> e is \x1 -> .. \xn -> e.
                  declare
                     Result : Leander.Syntax.Expressions.Reference := Expr;
                  begin
                     for Pat of reverse Pats loop
                        Result :=
                          Leander.Syntax.Expressions.Lambda (Loc, Pat, Result);
                     end loop;
                     return Result;
                  end;
               end if;

               --  Anything else has to be matched, so the lambda becomes a
               --  one-equation function, and the equation compiler does the
               --  matching (Haskell 2010, section 3.3):
               --
               --    \p1 .. pn -> e  =  let f p1 .. pn = e in f
               --
               --  Monomorphic, like any lambda, and because the group is
               --  synthesised for exactly one use.
               declare
                  Fn : constant String :=
                         Leander.Names.To_String (Leander.Names.New_Name);
                  Bs : constant Leander.Syntax.Bindings.Reference :=
                         Leander.Syntax.Bindings.Empty (Monomorphic => True);
               begin
                  Bs.Add_Binding (Loc, Fn, Pats, Expr);
                  return Syntax.Expressions.Let
                    (Loc, Bs, Leander.Syntax.Expressions.Variable (Loc, Fn));
               end;
            end;
         end;
      elsif Tok = Tok_Let then
         declare
            Loc : constant Source.Source_Location := Current_Source_Location;
            Bs  : constant Leander.Syntax.Bindings.Reference :=
                    Leander.Syntax.Bindings.Empty;
         begin
            Scan;
            Bindings.Parse_Binding_Block (Context, Bs);
            if Tok /= Tok_In then
               Error ("expected 'in' or binding at " & Tok'Image);
            else
               Scan;
            end if;

            declare
               Expr : constant Syntax.Expressions.Reference :=
                        Parse_Expression (Context);
            begin
               return Syntax.Expressions.Let
                 (Loc, Bs, Expr);
            end;
         end;
      elsif Tok = Tok_Case then
         Scan;
         declare
            Loc  : constant Source.Source_Location := Current_Source_Location;
            F_Id : constant Leander.Names.Leander_Name :=
                     Leander.Names.New_Name;
            E    : constant Syntax.Expressions.Reference :=
                     Parse_Expression (Context);
            Bs   : constant Leander.Syntax.Bindings.Reference :=
                     Leander.Syntax.Bindings.Empty (Monomorphic => True);

            procedure On_Alt
              (Alt : Case_Alt_Record);

            ------------
            -- On_Alt --
            ------------

            procedure On_Alt
              (Alt : Case_Alt_Record)
            is
            begin
               Bs.Add_Binding
                 (Alt.Pat.Location,
                  Leander.Names.To_String (F_Id),
                  [Alt.Pat],
                  Alt.Exp,
                  Ada.Strings.Unbounded.To_String (Alt.Fallthrough));
            end On_Alt;
         begin
            if Tok = Tok_Of then
               Scan;
            else
               Error ("missing 'of'");
            end if;

            Case_Alt_Parser.Parse_Sequence (Context, On_Alt'Access);

            return Syntax.Expressions.Let
              (Loc, Bs,
               Leander.Syntax.Expressions.Application
                 (E.Location,
                  Leander.Syntax.Expressions.Variable
                    (E.Location,
                     Leander.Names.To_String (F_Id)),
                  E));
         end;
      elsif Tok = Tok_If then
         declare
            Loc        : constant Source.Source_Location :=
                           Current_Source_Location;
            Cond, T, F : Syntax.Expressions.Reference;
         begin
            Scan;
            Cond := Parse_Expression (Context);
            Skip_Semi_Before (Tok_Then);
            if Tok = Tok_Then then
               Scan;
               T := Parse_Expression (Context);
               Skip_Semi_Before (Tok_Else);
               if Tok = Tok_Else then
                  Scan;
                  F := Parse_Expression (Context);
               else
                  Error ("missing 'else'");
                  F := Syntax.Expressions.Constructor
                         (Loc, Prelude_Key ("False"));
               end if;
            else
               Error ("missing 'then'");
               T := Syntax.Expressions.Constructor
                      (Loc, Prelude_Key ("True"));
               F := Syntax.Expressions.Constructor
                      (Loc, Prelude_Key ("False"));
            end if;

            return Make_If (Loc, Cond, T, F);
         end;

      elsif Tok = Tok_Do then
         Scan;
         declare

            package Statement_Lists is
              new Ada.Containers.Indefinite_Doubly_Linked_Lists
                (Statement_Record);

            Stmts : Statement_Lists.List;

            procedure On_Statement (Item : Statement_Record);

            function To_Expression
              (Position : Statement_Lists.Cursor)
            return Syntax.Expressions.Reference;

            ------------------
            -- On_Statement --
            ------------------

            procedure On_Statement (Item : Statement_Record) is
            begin
               Stmts.Append (Item);
            end On_Statement;

            -------------------
            -- To_Expression --
            -------------------

            function To_Expression
              (Position : Statement_Lists.Cursor)
            return Syntax.Expressions.Reference
            is
               use Leander.Syntax.Expressions;
               use Statement_Lists;
               Stmt     : constant Statement_Record :=
                            Element (Position);
               Next_Pos : constant Statement_Lists.Cursor :=
                            Next (Position);
            begin
               case Stmt.Class is
               when Expression_Statement =>
                  if Has_Element (Next_Pos) then
                     return Application
                       (Stmt.Location,
                        Application
                          (Stmt.Location,
                           Variable
                             (Stmt.Location,
                              Prelude_Key (">>")),
                           Stmt.Expression),
                        To_Expression (Next_Pos));
                  else
                     return Stmt.Expression;
                  end if;
               when Binding_Statement =>
                  if not Has_Element (Next_Pos) then
                     Ada.Text_IO.Put_Line
                       (Leander.Source.Show (Stmt.Location)
                        & ": binding cannot be the last expression");
                     return Stmt.Value;
                  elsif Stmt.Pattern.Is_Variable then
                     --  x <- e ; rest  ==>  e >>= \x -> rest
                     --
                     --  A lambda keeps the continuation monomorphic at the
                     --  point of use.  The equivalent named binding (below)
                     --  is generalised as its own binding group, which turns
                     --  a class constraint arising in the continuation into a
                     --  dictionary parameter that the >>= call site never
                     --  supplies -- e.g. `x <- act; print (show x)` then
                     --  reduces to garbage.
                     return Application
                       (Stmt.Location,
                        Application
                          (Stmt.Location,
                           Variable (Stmt.Location, Prelude_Key (">>=")),
                           Stmt.Value),
                        Syntax.Expressions.Lambda
                          (Stmt.Location,
                           Stmt.Pattern,
                           To_Expression (Next_Pos)));
                  else
                     declare
                        Rest : constant Syntax.Expressions.Reference :=
                                 To_Expression (Next_Pos);
                        --  A fresh name, not a fixed "$ok": To_Expression
                        --  recurses, so a do-block with two pattern binds
                        --  would otherwise nest two bindings of the same
                        --  name.
                        Ok   : constant String :=
                                 Leander.Names.To_String
                                   (Leander.Names.New_Name);
                        Bs   : constant Syntax.Bindings.Reference :=
                                 Syntax.Bindings.Empty
                                   (Monomorphic => True);
                     begin
                        Bs.Add_Binding
                          (Stmt.Location, Ok, [Stmt.Pattern], Rest);

                        declare
                           E_Let : constant Syntax.Expressions.Reference :=
                                     Syntax.Expressions.Let
                                       (Stmt.Location,
                                        Bs,
                                        Application
                                          (Stmt.Location,
                                           Application
                                             (Stmt.Location,
                                              Variable
                                                (Stmt.Location,
                                                 Prelude_Key (">>=")),
                                              Stmt.Value),
                                           Variable (Stmt.Location, Ok)));
                        begin
                           return E_Let;
                        end;
                     end;
                  end if;
               when Let_Statement =>
                  return Syntax.Expressions.Let
                    (Stmt.Location,
                     Stmt.Bindings,
                     To_Expression (Next_Pos));
               end case;
            end To_Expression;

         begin
            Statement_Sequence_Parser.Parse_Sequence
              (Context, On_Statement'Access);
            return To_Expression (Stmts.First);
         end;
      else
         Error ("expected to be at an expression near " & Tok'Image);
         raise Parse_Error;
      end if;
   end Parse_Left_Expression;

   --------------------
   -- Parse_Patterns --
   --------------------

   function Parse_Patterns
     (Context : Parse_Context'Class)
   return Leander.Syntax.Patterns.Reference_Array
   is
      use type Leander.Syntax.Expressions.Reference;
      use type Leander.Syntax.Patterns.Reference_Array;
   begin
      if not At_Atomic_Expression then
         return [];
      end if;

      declare
         Expr : constant Syntax.Expressions.Reference :=
                  Parse_Atomic_Expression (Context);
         Pat  : constant Syntax.Patterns.Reference :=
                  (if Expr = null then null else Expr.To_Pattern);
      begin
         if Expr = null then
            return [];
         end if;
         if At_Atomic_Expression then
            return Pat & Parse_Patterns (Context);
         else
            return [Pat];
         end if;
      end;
   end Parse_Patterns;

   ---------------------
   -- Parse_Statement --
   ---------------------

   function Parse_Statement
     (Context : Parse_Context'Class)
   return Statement_Record
   is
      Loc : constant Source.Source_Location := Current_Source_Location;
   begin
      if Tok = Tok_Let then
         declare
            Bs  : constant Leander.Syntax.Bindings.Reference :=
                    Leander.Syntax.Bindings.Empty;
         begin
            Scan;
            Bindings.Parse_Binding_Block (Context, Bs);

            if Tok = Tok_In then
               --  "let decls in e" written as a statement is an
               --  expression statement.
               Scan;
               return Statement_Record'
                 (Class      => Expression_Statement,
                  Location   => Loc,
                  Expression =>
                    Syntax.Expressions.Let
                      (Loc, Bs, Parse_Expression (Context)));
            end if;

            return Statement_Record'
              (Class    => Let_Statement,
               Location => Loc,
               Bindings => Bs);
         end;
      else
         declare
            E : Syntax.Expressions.Reference :=
                  Parse_Expression (Context);
         begin
            if Tok = Tok_Left_Arrow then
               declare
                  Pat : constant Syntax.Patterns.Reference :=
                          E.To_Pattern;
               begin
                  Scan;
                  E := Parse_Expression (Context);
                  return Statement_Record'
                    (Class    => Binding_Statement,
                     Location => Loc,
                     Pattern  => Pat,
                     Value    => E);
               end;
            else
               return Statement_Record'
                 (Class      => Expression_Statement,
                  Location   => Loc,
                  Expression => E);
            end if;
         end;
      end if;
   end Parse_Statement;

   --------------------
   -- With_Signature --
   --------------------

   function With_Signature
     (Context : Parse_Context'Class;
      Expr    : Leander.Syntax.Expressions.Reference)
      return Leander.Syntax.Expressions.Reference
   is
   begin
      if Tok /= Tok_Colon_Colon then
         return Expr;
      end if;

      declare
         Loc : constant Source.Source_Location := Current_Source_Location;
      begin
         Scan;
         declare
            Signature : constant Syntax.Qualified_Types.Reference :=
                          Leander.Parser.Types.Parse_Qualified_Type_Expression
                            (Context);
            Name      : constant String :=
                          Leander.Names.To_String (Leander.Names.New_Name);
            Bindings  : constant Syntax.Bindings.Reference :=
                          Syntax.Bindings.Empty;
         begin
            Bindings.Add_Type (Loc, Name, Signature);
            Bindings.Add_Binding (Loc, Name, [], Expr);
            return Syntax.Expressions.Let
              (Loc, Bindings, Syntax.Expressions.Variable (Loc, Name));
         end;
      end;
   end With_Signature;

   -----------------
   -- Priority_Of --
   -----------------

   function Priority_Of
     (Context  : Parse_Context'Class;
      Operator : String)
      return Natural
   is (Natural (Fixity_Of (Fixity_Key (Context, Operator)).Priority));

end Leander.Parser.Expressions;
