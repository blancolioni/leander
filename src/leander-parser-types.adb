with Ada.Containers.Doubly_Linked_Lists;
with Ada.Strings.Unbounded;

with Leander.Core.Kinds;
with Leander.Core.Types;
with Leander.Core.Tyvars;
with Leander.Environment;
with Leander.Names;
with Leander.Scopes;
with Leander.Parser.Tokens;            use Leander.Parser.Tokens;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;

package body Leander.Parser.Types is

   function At_Atomic_Type return Boolean
   is (At_Name or else Tok <= [Tok_Left_Bracket, Tok_Left_Paren]);

   -----------------------
   -- Parse_Atomic_Type --
   -----------------------

   function Parse_Atomic_Type
     (Context : Parse_Context'Class)
      return Leander.Syntax.Types.Reference
   is
      use Leander.Syntax.Types;
      use type Leander.Scopes.Reference;
      Loc    : constant Leander.Source.Source_Location :=
                 Current_Source_Location;

      function Scan_Rest_Of_Tuple
        (First : Leander.Syntax.Types.Reference)
         return Leander.Syntax.Types.Reference;

      ------------------------
      -- Scan_Rest_Of_Tuple --
      ------------------------

      function Scan_Rest_Of_Tuple
        (First : Leander.Syntax.Types.Reference)
         return Leander.Syntax.Types.Reference
      is

         function Go return Leander.Syntax.Types.Reference_Array;

         --------
         -- Go --
         --------

         function Go return Leander.Syntax.Types.Reference_Array is
         begin
            if Tok = Tok_Comma then
               Scan;
               declare
                  T : constant Reference := Parse_Type_Expression (Context);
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

         Ts : constant Reference_Array := Go;
         Count : constant Positive := Ts'Length;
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
      end Scan_Rest_Of_Tuple;

   begin
      if Tok = Tok_Identifier and then Is_Alphanumeric_Identifier (Tok_Text)
      then
         --  This site reads Tok_Text and scans directly rather than going
         --  through Scan_Identifier, so a hook placed there alone would
         --  leave qualified type names silently unqualified.
         declare
            Written : constant String := Scan_Qualified_Name;
            Simple  : constant String := Last_Name_Component (Written);
         begin
            if Is_Constructor (Simple) then
               declare
                  Key : constant String :=
                          Context.Resolve
                            (Written, Leander.Scopes.Type_Space, Loc);
               begin
                  --  Resolving settles whether the name may be written
                  --  here -- an import that hides a type never inserts it
                  --  under its bare key. What goes into the type
                  --  expression, though, has to be the type's own id: a
                  --  TCon is identified by name, and the exporting module
                  --  built its constructors' schemes against the
                  --  unprefixed one, so emitting the key itself would
                  --  leave "Shapes.Shape" and "Shape" refusing to unify.
                  if Context.Environment.Exists
                    (Leander.Names.To_Leander_Name (Key),
                     Leander.Environment.Type_Constructor)
                  then
                     return Constructor
                       (Loc,
                        Core.To_String
                          (Context.Environment.Data_Type
                             (Core.To_Conid (Key)).Id));
                  elsif Context.Environment.Synonym_Key (Key) /= "" then
                     --  A synonym in scope, named by its key in the
                     --  process's synonym table, which To_Core expands
                     --  (#164).
                     return Constructor
                       (Loc, Context.Environment.Synonym_Key (Key));
                  else
                     --  Not a type in scope, yet: it may be declared
                     --  further down. A name qualified by an import has
                     --  been checked already, against the module it
                     --  names; one qualified by this module's own name
                     --  resolves to the bare name, and is checked as that
                     --  is (#221).
                     if Key = Simple and then Context.Scope /= null then
                        Context.Scope.Defer_Type (Key, Loc);
                     end if;
                     return Constructor (Loc, Key);
                  end if;
               end;
            else
               --  A type variable is never qualified, and
               --  Scan_Qualified_Name will not have joined a run behind a
               --  lowercase component anyway.
               return Variable (Loc, Written);
            end if;
         end;
      elsif At_Variable then
         return T : constant Reference := Variable (Loc, Tok_Text) do
            Scan;
         end return;
      elsif At_Constructor then
         return T : constant Reference := Constructor (Loc, Tok_Text) do
            Scan;
         end return;
      elsif Tok = Tok_Left_Bracket then
         Scan;
         if Tok = Tok_Right_Bracket then
            return T : constant Reference := Constructor (Loc, "[]") do
               Scan;
            end return;
         else
            declare
               Inner : constant Reference := Parse_Type_Expression (Context);
            begin
               Expect (Tok_Right_Bracket, [Tok_Right_Arrow, Tok_Identifier]);
               return Application (Loc, Constructor (Loc, "[]"), Inner);
            end;
         end if;
      elsif Tok = Tok_Left_Paren then
         Scan;
         if Tok = Tok_Right_Paren then
            Scan;
            return Constructor (Loc, "()");
         elsif Tok = Tok_Comma then
            --  "(,)", "(,,)", ...: a tuple's constructor written alone, so
            --  that it can be partly applied, as in "instance Functor
            --  ((,) a)" (#84).
            declare
               Commas : Natural := 0;
            begin
               while Tok = Tok_Comma loop
                  Commas := Commas + 1;
                  Scan;
               end loop;
               Expect (Tok_Right_Paren, [Tok_Right_Arrow, Tok_Identifier]);
               return Constructor (Loc, '(' & [1 .. Commas => ','] & ')');
            end;
         elsif Tok = Tok_Right_Arrow and then Next_Tok = Tok_Right_Paren then
            --  "(->)": the function type's constructor written alone, as
            --  in "instance Functor ((->) r)" (#84).
            Scan;
            Scan;
            return Constructor (Loc, "(->)");
         else
            declare
               Inner : constant Reference := Parse_Type_Expression (Context);
            begin
               if Tok = Tok_Comma then
                  return Scan_Rest_Of_Tuple (Inner);
               elsif Tok = Tok_Right_Paren then
                  Scan;
                  return Inner;
               else
                  Error ("missing ')'");
                  Skip_To ([Tok_Right_Arrow, Tok_Identifier], []);
                  return Inner;
               end if;
            end;
         end if;
      else
         Error ("expected an atomic type at " & Tok'Image);
         raise Parse_Error;
      end if;

   end Parse_Atomic_Type;

   -----------------
   -- Class_Ahead --
   -----------------

   function Class_Ahead
     (Context : Parse_Context'Class;
      Start   : Natural)
      return Natural
   is
      use type Leander.Scopes.Reference;
      use Ada.Strings.Unbounded;

      function Tok_At (Ahead : Natural) return Token
      is (if Ahead = 0 then Tok else Next_Tok (Ahead));

      function Name_At (Ahead : Natural) return Boolean
      is (Tok_At (Ahead) = Tok_Identifier
          and then Is_Alphanumeric_Identifier (Tok_Text (Ahead)));

      Name     : Unbounded_String;
      Position : Natural := Start;
   begin
      loop
         if not Name_At (Position)
           or else not Is_Constructor (Tok_Text (Position))
         then
            return 0;
         end if;
         Append (Name, String'(Tok_Text (Position)));
         Position := Position + 1;
         exit when Tok_At (Position) /= Tok_Identifier
           or else Tok_Text (Position) /= ".";
         Append (Name, String'("."));
         Position := Position + 1;
      end loop;

      if not Name_At (Position)
        or else Is_Constructor (Tok_Text (Position))
      then
         return 0;
      elsif Leander.Scopes.Is_Qualified (To_String (Name)) then
         --  Asked quietly: a name that does not resolve is not a class,
         --  and the context is read as a type instead.
         if Context.Scope = null then
            return 0;
         end if;
         declare
            Key     : Unbounded_String;
            Message : Unbounded_String;
         begin
            Context.Scope.Resolve
              (To_String (Name), Leander.Scopes.Class_Space, Key, Message);
            return (if Message = Null_Unbounded_String
                    then Position + 1 - Start
                    else 0);
         end;
      elsif Context.Environment.Exists
              (Leander.Names.To_Leander_Name (To_String (Name)),
               Leander.Environment.Class_Binding)
      then
         return Position + 1 - Start;
      else
         return 0;
      end if;
   end Class_Ahead;

   ----------------
   -- At_Context --
   ----------------

   function At_Context
     (Context : Parse_Context'Class)
      return Boolean
   is
      Length : constant Natural := Class_Ahead (Context, 0);
   begin
      return Tok = Tok_Left_Paren
        or else (Length > 0
                 and then Next_Tok (Length) = Tok_Double_Right_Arrow);
   end At_Context;

   ----------------------
   -- Parse_Constraint --
   ----------------------

   function Parse_Constraint
     (Context : Parse_Context'Class)
      return Leander.Core.Predicates.Predicate_Array
   is
      package Predicate_Lists is
        new Ada.Containers.Doubly_Linked_Lists
          (Leander.Core.Predicates.Instance,
           Leander.Core.Predicates."=");
      Ps     : Predicate_Lists.List;

      function At_Predicate return Boolean
      is (Class_Ahead (Context, 0) > 0);

      function Parse_Predicate
        return Leander.Core.Predicates.Instance;

      ---------------------
      -- Parse_Predicate --
      ---------------------

      function Parse_Predicate
        return Leander.Core.Predicates.Instance
      is
         Loc     : constant Source.Source_Location :=
                     Current_Source_Location;
         Written : constant String := Scan_Qualified_Name;
         Key     : constant String :=
                     (if Leander.Scopes.Is_Qualified (Written)
                      then Context.Resolve
                        (Written, Leander.Scopes.Class_Space, Loc)
                      else Written);

         function Class_Name return String;
         --  The class's own name.  A predicate names its class by that,
         --  not by the key a qualified name resolves to, as a type
         --  expression names a type (#209).

         ----------------
         -- Class_Name --
         ----------------

         function Class_Name return String is
         begin
            if Leander.Scopes.Is_Qualified (Written)
              and then Context.Environment.Exists
                         (Leander.Names.To_Leander_Name (Key),
                          Leander.Environment.Class_Binding)
            then
               return Core.To_String
                 (Context.Environment.Get_Class (Core.To_Conid (Key)).Id);
            else
               return Key;
            end if;
         end Class_Name;

         Con     : constant String := Class_Name;
         Var     : constant String := Scan_Identifier;
      begin
         return Leander.Core.Predicates.Predicate
           (Con,
            Leander.Core.Types.TVar
              (Leander.Core.Tyvars.Tyvar
                   (Core.To_Varid (Var), Leander.Core.Kinds.Star)));
      end Parse_Predicate;

   begin
      if At_Predicate then
         Ps.Append (Parse_Predicate);
         Expect (Tok_Double_Right_Arrow, [Tok_Left_Paren, Tok_Identifier]);
      elsif Tok = Tok_Left_Paren and then Class_Ahead (Context, 1) > 0 then
         Scan;
         while At_Predicate loop
            Ps.Append (Parse_Predicate);
            if Tok = Tok_Comma then
               Scan;
               if not At_Predicate then
                  Error ("expected a predicate");
                  Skip_To ([], [Tok_Right_Paren]);
                  exit;
               end if;
            elsif At_Predicate then
               Error ("missing ','");
            end if;
         end loop;
         Expect (Tok_Right_Paren, [Tok_Double_Right_Arrow]);
         Expect (Tok_Double_Right_Arrow, [Tok_Left_Paren, Tok_Identifier]);
      end if;
      return [for P of Ps => P];
   end Parse_Constraint;

   -------------------------------------
   -- Parse_Qualified_Type_Expression --
   -------------------------------------

   function Parse_Qualified_Type_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Qualified_Types.Reference
   is
      Ps   : constant Core.Predicates.Predicate_Array :=
               Parse_Constraint (Context);
      Expr : constant Syntax.Types.Reference :=
               Parse_Type_Expression (Context);
   begin
      return Syntax.Qualified_Types.Qualified_Type (Ps, Expr);
   end Parse_Qualified_Type_Expression;

   ---------------------------
   -- Parse_Type_Expression --
   ---------------------------

   function Parse_Type_Expression
     (Context : Parse_Context'Class)
      return Leander.Syntax.Types.Reference
   is
      use Leander.Syntax.Types;
      Loc    : constant Leander.Source.Source_Location :=
                 Current_Source_Location;


      Expr : Reference := Parse_Atomic_Type (Context);
   begin

      while At_Atomic_Type loop
         declare
            Right : constant Reference := Parse_Atomic_Type (Context);
         begin
            Expr := Application (Loc, Expr, Right);
         end;
      end loop;

      if Tok = Tok_Right_Arrow then
         Scan;
         declare
            Target : constant Reference := Parse_Type_Expression (Context);
         begin
            Expr :=
              Application
                (Loc,
                 Application
                   (Loc,
                    Constructor (Loc, "(->)"), Expr),
               Target);
         end;
      end if;

      return Expr;
   end Parse_Type_Expression;

end Leander.Parser.Types;
