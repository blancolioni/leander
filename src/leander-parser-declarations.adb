with Ada.Containers.Vectors;

with Leander.Prelude_Names;
with Leander.Core.Binding_Groups;
with Leander.Core.Kinds;
with Leander.Core.Predicates;
with Leander.Core.Schemes;
with Leander.Core.Type_Synonyms;
with Leander.Core.Types;
with Leander.Core.Tyvars;
with Leander.Data_Types;
with Leander.Data_Types.Builder;
with Leander.Host_Types;
with Leander.Names;
with Leander.Parser.Bindings;
with Leander.Parser.Expressions;
with Leander.Parser.Tokens;            use Leander.Parser.Tokens;
with Leander.Parser.Lexical;           use Leander.Parser.Lexical;
with Leander.Parser.Types;
with Leander.Source;

with Leander.Syntax.Bindings;
with Leander.Syntax.Classes;
with Leander.Syntax.Deriving;
with Leander.Syntax.Expressions;
with Leander.Syntax.Patterns;
with Leander.Syntax.Qualified_Types;
with Leander.Syntax.Records;
with Leander.Syntax.Types;

package body Leander.Parser.Declarations is

   --  A data type declared with field labels, whose selector functions
   --  are added to its module's bindings once the module's declarations
   --  are all in, so that a clash with a binding of the same name is seen
   --  wherever in the module the binding is.
   type Selector_Source is
      record
         Data_Type : Leander.Data_Types.Reference;
         Location  : Leander.Source.Source_Location;
      end record;

   package Selector_Source_Vectors is
     new Ada.Containers.Vectors (Positive, Selector_Source);

   Pending_Selectors : Selector_Source_Vectors.Vector;

   procedure Add_Selectors
     (Bindings : Leander.Syntax.Bindings.Reference;
      Source   : Selector_Source);
   --  One function for each of Source's labels, selecting that field from
   --  whichever of its constructors has it (Haskell 2010, section 3.15.1).

   package Name_Vectors is
     new Ada.Containers.Vectors
       (Positive, Leander.Names.Leander_Name, Leander.Names."=");

   package Syntax_Type_Vectors is
     new Ada.Containers.Vectors
       (Positive, Leander.Syntax.Types.Reference,
        Leander.Syntax.Types."=");

   type Nullable_Core_Type is
     access constant Leander.Core.Types.Instance'Class;

   package Core_Type_Vectors is
     new Ada.Containers.Vectors (Positive, Nullable_Core_Type);

   procedure Parse_Class_Declaration
     (Context : in out Parse_Context'Class);

   procedure Parse_Data_Declaration
     (Context    : Parse_Context'Class;
      Is_Newtype : Boolean);
   --  Handles both 'data' and 'newtype': the grammar is the same, except
   --  that a newtype must declare exactly one constructor of exactly one
   --  field, which is what makes its zero-cost representation possible.

   procedure Parse_Foreign_Import
     (Context : Parse_Context'Class);

   --  A foreign export (ADR 0004) is compiled as a binding of its own,
   --  Leander.Names.Export_Binding, whose signature is the export's type
   --  and whose body is the entity: inference then checks the entity
   --  against the type as against any signature, and applies its
   --  dictionaries.

   type Pending_Export is
      record
         Location  : Leander.Source.Source_Location;
         Name      : Leander.Names.Leander_Name;
         Signature : Leander.Syntax.Qualified_Types.Reference;
      end record;

   --  A module's default declaration (Haskell 2010, section 4.3.4), of
   --  which it may have one.

   type Pending_Defaults is
      record
         Present  : Boolean := False;
         Location : Leander.Source.Source_Location;
         Types    : Syntax_Type_Vectors.Vector;
      end record;

   package Pending_Export_Vectors is
     new Ada.Containers.Vectors (Positive, Pending_Export);

   procedure Parse_Foreign_Export
     (Context  : Parse_Context'Class;
      Location : Leander.Source.Source_Location;
      Bindings : Leander.Syntax.Bindings.Reference;
      Exports  : in out Pending_Export_Vectors.Vector);
   --  After "foreign export": add the export's binding and signature to
   --  Bindings, and the export to Exports, to be checked and recorded
   --  once the module's declarations are all in (Record_Exports).

   procedure Parse_Default_Declaration
     (Context  : Parse_Context'Class;
      Location : Leander.Source.Source_Location;
      Defaults : in out Pending_Defaults);
   --  At "default": add its types to Defaults, to be checked and recorded
   --  once the module's declarations are all in (Record_Defaults).

   procedure Record_Defaults
     (Context  : Parse_Context'Class;
      Defaults : Pending_Defaults);
   --  Check that each type is an instance of Num, now that every synonym
   --  and instance the module declares is known, and give the environment
   --  those that are.

   procedure Record_Exports
     (Context : Parse_Context'Class;
      Exports : Pending_Export_Vectors.Vector);
   --  Check each export's type, now that every synonym the module
   --  declares is known, and record the export in the module's
   --  environment.

   procedure Parse_Type_Synonym_Declaration
     (Context : Parse_Context'Class);

   procedure Parse_Instance_Declaration
     (Context : in out Parse_Context'Class);

   procedure Parse_Constraints
     (Context        : Parse_Context'Class;
      Add_Constraint : not null access
        procedure (Constraint_Name : String;
                   Variable_Name   : String));

   procedure Skip_Declaration;

   -------------------
   -- Add_Selectors --
   -------------------

   procedure Add_Selectors
     (Bindings : Leander.Syntax.Bindings.Reference;
      Source   : Selector_Source)
   is
      DT  : constant Leander.Data_Types.Reference := Source.Data_Type;
      Loc : constant Leander.Source.Source_Location := Source.Location;
   begin
      for Index in 1 .. DT.Constructor_Count loop
         for Label_Name of DT.Constructor_Labels (Index) loop
            declare
               Label : constant String :=
                         Leander.Names.To_String (Label_Name);
            begin
               if (for some Earlier in 1 .. Index - 1 =>
                     DT.Label_Position (Earlier, Label) > 0)
               then
                  null;
               elsif Bindings.Binds (Label) then
                  Leander.Syntax.Records.Report
                    (Loc, "multiple declarations of " & Label);
               else
                  for Con in 1 .. DT.Constructor_Count loop
                     declare
                        Position : constant Natural :=
                                     DT.Label_Position (Con, Label);
                     begin
                        if Position > 0 then
                           Bindings.Add_Binding
                             (Loc, Label,
                              [Leander.Syntax.Patterns.Constructor
                                 (Loc,
                                  Leander.Core.To_String
                                    (DT.Constructor_Name (Con)),
                                  [for Arg in 1 .. DT.Constructor_Arity (Con)
                                   => (if Arg = Position
                                     then Leander.Syntax.Patterns.Variable
                                       (Loc, "x")
                                     else Leander.Syntax.Patterns.Wildcard
                                       (Loc))])],
                              Leander.Syntax.Expressions.Variable
                                (Loc, "x"));
                        end if;
                     end;
                  end loop;

                  if (for some Con in 1 .. DT.Constructor_Count =>
                        DT.Label_Position (Con, Label) = 0)
                  then
                     Bindings.Add_Binding
                       (Loc, Label,
                        [Leander.Syntax.Patterns.Wildcard (Loc)],
                        Leander.Syntax.Expressions.Application
                          (Loc,
                           Leander.Syntax.Expressions.Variable
                             (Loc, Leander.Prelude_Names.Key ("error")),
                           Leander.Syntax.Expressions.String_Literal
                             (Loc, "No match in record selector " & Label)));
                  end if;
               end if;
            end;
         end loop;
      end loop;
   end Add_Selectors;

   --------------------
   -- At_Declaration --
   --------------------

   function At_Declaration return Boolean is
   begin
      --  Tok_Import is here only so that an import written after other
      --  declarations is reported as being in the wrong place rather than
      --  silently ending the module. Parse_Module has already consumed
      --  every correctly placed one.
      return At_Variable or else At_Constructor or else
        Tok <= [Tok_Class, Tok_Data, Tok_Default, Tok_Foreign, Tok_Import,
                Tok_Infix, Tok_Infixl, Tok_Infixr,
                Tok_Instance, Tok_Newtype, Tok_Type,
                Tok_Left_Bracket, Tok_Left_Paren];
   end At_Declaration;

   -----------------------------
   -- Parse_Class_Declaration --
   -----------------------------

   procedure Parse_Class_Declaration
     (Context : in out Parse_Context'Class)
   is

      Builder : Leander.Syntax.Classes.Builder_Instance;

      procedure Add_Constraint
        (Constraint_Name : String;
         Variable_Name   : String);

      --------------------
      -- Add_Constraint --
      --------------------

      procedure Add_Constraint
        (Constraint_Name : String;
         Variable_Name   : String)
      is
         Name : constant Leander.Names.Leander_Name :=
                  Leander.Names.To_Leander_Name (Constraint_Name);
      begin
         if Context.Environment.Exists
           (Name, Leander.Environment.Class_Binding)
         then
            Builder.Add_Constraint (Constraint_Name, Variable_Name);
         else
            Error ("no such class: " & Constraint_Name);
         end if;
      end Add_Constraint;

   begin
      pragma Assert (Tok = Tok_Class);
      Scan;

      Parse_Constraints (Context, Add_Constraint'Access);

      if not At_Constructor_Name then
         Error ("missing class constructor");
         Skip_Declaration;
         return;
      end if;

      declare
         Name  : constant String := Scan_Identifier;
         Varid : constant String :=
                   (if At_Variable_Name
                    then Scan_Identifier
                    else "*");
         Tyvar : constant Leander.Core.Types.Reference :=
                   Leander.Core.Types.TVar
                     (Leander.Core.Tyvars.Tyvar
                        (Core.To_Varid (Varid), Leander.Core.Kinds.Star));

      begin
         if Varid = "*" then
            Error ("missing type variable");
         end if;

         Builder.Start_Class (Name, Varid);

         --  "where" and the declarations after it are optional (Haskell
         --  2010, section 4.3.1): a class can have superclasses and no
         --  methods. Without one, the next declaration starts here (#189).
         if Tok /= Tok_Where
           and then Tok not in Tok_Semi | Tok_Right_Brace | Tok_End_Of_File
         then
            Error ("missing 'where'");
            Skip_Declaration;
            return;
         end if;

         declare
            Constraints : constant Leander.Core.Predicates.Predicate_Array :=
                            [Leander.Core.Predicates.Predicate
                               (Name, Tyvar)];
            Bindings    : constant Leander.Syntax.Bindings.Reference :=
                            Leander.Syntax.Bindings.Empty
                              (Leander.Core.Class_Context, Constraints);
         begin
            if Tok = Tok_Where then
               Scan;
               Leander.Parser.Bindings.Parse_Binding_Block
                 (Context, Bindings);
            end if;

            Builder.Add_Bindings (Bindings.To_Core);
            Context.Environment.Type_Class (Builder.Get_Class);
         end;
      end;
   end Parse_Class_Declaration;

   -----------------------
   -- Parse_Constraints --
   -----------------------

   procedure Parse_Constraints
     (Context        : Parse_Context'Class;
      Add_Constraint : not null access
        procedure (Constraint_Name : String;
                   Variable_Name   : String))
   is
      function Is_Type_Class (Name : String) return Boolean
      is (Context.Environment.Exists
          (Leander.Names.To_Leander_Name (Name),
             Leander.Environment.Class_Binding));

   begin
      if At_Constructor_Name
        and then Next_Tok = Tok_Identifier
        and then Next_Tok (2) = Tok_Double_Right_Arrow
      then
         if Is_Type_Class (Tok_Text) then
            Add_Constraint (Tok_Text, Tok_Text (1));
         else
            Error ("no such class: " & Tok_Text);
         end if;

         Scan;
         if not At_Variable_Name then
            Error ("expected a type variable");
         end if;
         Scan;
         Scan;
      elsif Tok = Tok_Left_Paren then
         Scan;
         while At_Constructor_Name loop
            if not Is_Type_Class (Tok_Text) then
               Error ("no such class: " & Tok_Text);
            end if;
            declare
               Class_Name : constant String := Tok_Text;
            begin
               Scan;
               if At_Variable_Name then
                  declare
                     Var_Name : constant String := Tok_Text;
                  begin
                     Scan;
                     Add_Constraint (Class_Name, Var_Name);
                  end;
               else
                  Error ("expected a type variable");
               end if;
            end;

            if Tok = Tok_Comma then
               Scan;
               if not At_Constructor_Name then
                  Error ("missing class context");
               end if;
            elsif At_Constructor_Name then
               Error ("missing ','");
            end if;
         end loop;

         if Tok = Tok_Right_Paren then
            Scan;
         else
            Error ("missing ')' at " & Tok_Text);
         end if;

         if Tok = Tok_Double_Right_Arrow then
            Scan;
         else
            Error ("missing '=>'");
         end if;
      end if;
   end Parse_Constraints;

   ----------------------------
   -- Parse_Data_Declaration --
   ----------------------------

   procedure Parse_Data_Declaration
     (Context    : Parse_Context'Class;
      Is_Newtype : Boolean)
   is
      Builder         : Leander.Data_Types.Builder.Data_Type_Builder;
      Derived_Max     : constant := 16;
      Derived_Classes : Leander.Names.Name_Array (1 .. Derived_Max);
      Derived_Count   : Natural := 0;
      Derived_Loc     : Leander.Source.Source_Location :=
                          Leander.Source.No_Location;
      Keyword         : constant String :=
                          (if Is_Newtype then "newtype" else "data");
      Con_Count       : Natural := 0;
      Declared_At     : constant Leander.Source.Source_Location :=
                          Current_Source_Location;
      Field_Labels    : Name_Vectors.Vector;
      Field_Types     : Core_Type_Vectors.Vector;
      Field_Error     : Boolean := False;
      --  Set when the fields are declared wrongly, so that there are no
      --  selectors to be wrong as well.

      procedure Parse_Fields
        (Con_Args : in out Syntax_Type_Vectors.Vector;
         Labels   : in out Name_Vectors.Vector);
      --  { f1, f2 :: t1, f3 :: t2, ... }: the constructor's fields, in
      --  order, with the type of each.

      procedure Check_Field_Type
        (Label     : Leander.Names.Leander_Name;
         Core_Type : Leander.Core.Types.Reference);
      --  A label shared by several constructors has the same type in each
      --  (Haskell 2010, section 4.2.1).

      function At_Strictness_Flag return Boolean
      is (Tok = Tok_Identifier and then Tok_Text = "!");

      procedure Skip_Strictness_Flag;
      --  A field's strictness flag (Haskell 2010, section 4.2.1) is
      --  accepted, and for now has no effect: the constructor is as lazy
      --  in that field as in any other (#188; #201 is to make it strict).
      --  A newtype's field cannot have one (section 4.2.3).

      --------------------------
      -- Skip_Strictness_Flag --
      --------------------------

      procedure Skip_Strictness_Flag is
      begin
         if At_Strictness_Flag then
            if Is_Newtype then
               Error ("a newtype's field cannot be strict");
            end if;
            Scan;
         end if;
      end Skip_Strictness_Flag;

      ----------------------
      -- Check_Field_Type --
      ----------------------

      procedure Check_Field_Type
        (Label     : Leander.Names.Leander_Name;
         Core_Type : Leander.Core.Types.Reference)
      is
         Index : constant Name_Vectors.Extended_Index :=
                   Field_Labels.Find_Index (Label);
      begin
         if Index = Name_Vectors.No_Index then
            Field_Labels.Append (Label);
            Field_Types.Append (Nullable_Core_Type (Core_Type));
         elsif not Leander.Core.Types.Equivalent
           (Field_Types (Index), Core_Type)
         then
            Error ("field " & Leander.Names.To_String (Label)
                   & " has a different type in another constructor");
            Field_Error := True;
         end if;
      end Check_Field_Type;

      ------------------
      -- Parse_Fields --
      ------------------

      procedure Parse_Fields
        (Con_Args : in out Syntax_Type_Vectors.Vector;
         Labels   : in out Name_Vectors.Vector)
      is
         Own_Labels : Name_Vectors.Vector;
      begin
         pragma Assert (Tok = Tok_Left_Brace);
         Scan;
         while Tok /= Tok_Right_Brace loop
            declare
               First : constant Positive := Natural (Labels.Length) + 1;
            begin
               loop
                  if not At_Variable_Name then
                     Error ("expected a field name");
                     raise Parse_Error;
                  end if;

                  declare
                     Label : constant Leander.Names.Leander_Name :=
                               Leander.Names.To_Leander_Name (Tok_Text);
                  begin
                     if Own_Labels.Contains (Label) then
                        Error ("field " & Tok_Text & " is declared twice");
                        Field_Error := True;
                     end if;
                     Own_Labels.Append (Label);
                     Labels.Append (Label);
                  end;
                  Scan;
                  exit when Tok /= Tok_Comma;
                  Scan;
               end loop;

               if Tok /= Tok_Colon_Colon then
                  Error ("expected '::'");
                  raise Parse_Error;
               end if;
               Scan;

               Skip_Strictness_Flag;

               declare
                  Field_Type : constant Leander.Syntax.Types.Reference :=
                                 Parser.Types.Parse_Type_Expression (Context);
                  Core_Type  : constant Leander.Core.Types.Reference :=
                                 Field_Type.To_Core;
               begin
                  for I in First .. Natural (Labels.Length) loop
                     Con_Args.Append (Field_Type);
                     Check_Field_Type (Labels (I), Core_Type);
                  end loop;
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
      end Parse_Fields;

      function Is_Constructor_Operator (Name : String) return Boolean
      is (Name'Length > 1 and then Name (Name'First) = ':');
      --  A constructor operator, such as ":+".  ":" alone is built in.

      --------------------------
      -- At_Infix_Constructor --
      --------------------------

      function At_Infix_Constructor return Boolean is

         function Kind (Ahead : Natural) return Token
         is (if Ahead = 0 then Tok else Next_Tok (Ahead));

         function Text (Ahead : Natural) return String
         is (if Ahead = 0 then Tok_Text else Tok_Text (Ahead));

         Depth : Natural := 0;
         Index : Natural := 0;
      begin
         --  A constructor operator outside any brackets, before the end
         --  of this constructor.
         loop
            case Kind (Index) is
               when Tok_Left_Paren | Tok_Left_Bracket | Tok_Left_Brace =>
                  Depth := Depth + 1;
               when Tok_Right_Paren | Tok_Right_Bracket | Tok_Right_Brace =>
                  exit when Depth = 0;
                  Depth := Depth - 1;
               when Tok_Vertical_Bar | Tok_Semi | Tok_Deriving
                  | Tok_Equal | Tok_End_Of_File
                  =>
                  exit when Depth = 0;
               when Tok_Identifier =>
                  if Depth = 0
                    and then Is_Constructor_Operator (Text (Index))
                  then
                     return True;
                  end if;
               when Tok_Back_Tick =>
                  if Depth = 0
                    and then Kind (Index + 1) = Tok_Identifier
                    and then Is_Constructor (Text (Index + 1))
                    and then Kind (Index + 2) = Tok_Back_Tick
                  then
                     return True;
                  end if;
               when others =>
                  null;
            end case;
            Index := Index + 1;
         end loop;
         return False;
      end At_Infix_Constructor;

      -------------------------------
      -- Scan_Constructor_Operator --
      -------------------------------

      function Scan_Constructor_Operator return String is
      begin
         if Tok = Tok_Back_Tick then
            Scan;
            declare
               Name : constant String := Tok_Text;
            begin
               Scan;
               Scan;
               return Name;
            end;
         elsif Tok = Tok_Identifier
           and then Is_Constructor_Operator (Tok_Text)
         then
            declare
               Name : constant String := Tok_Text;
            begin
               Scan;
               return Name;
            end;
         else
            Error ("expected a constructor operator");
            raise Parse_Error;
         end if;
      end Scan_Constructor_Operator;

      ---------------------
      -- Add_Constructor --
      ---------------------

      procedure Add_Constructor
        (Data     : Leander.Core.Types.Reference;
         Con_Name : String;
         Con_Args : Syntax_Type_Vectors.Vector;
         Labels   : Leander.Names.Name_Array;
         Infix    : Boolean)
      is
         Count    : constant Natural := Natural (Con_Args.Length);
         Con_Type : Leander.Core.Types.Reference := Data;
      begin
         Con_Count := Con_Count + 1;
         if Is_Newtype and then Count /= 1 then
            Error
              ("a newtype constructor takes exactly one"
               & " argument; " & Con_Name & " takes"
               & Natural'Image (Count));
         end if;

         for I in reverse 1 .. Count loop
            Con_Type :=
              Leander.Core.Types.Fn
                (Con_Args.Element (I).To_Core, Con_Type);
         end loop;

         Builder.Add_Con
           (Leander.Core.To_Conid (Con_Name),
            Leander.Core.Schemes.Quantify
              (Con_Type.Get_Tyvars, [], Con_Type),
            Labels => Labels,
            Infix  => Infix);
      end Add_Constructor;

   begin
      pragma Assert (Tok = (if Is_Newtype then Tok_Newtype else Tok_Data));
      Scan;

      if not At_Constructor then
         Error ("expected a type constructor after '" & Keyword & "'");
         return;
      end if;

      --  Checked before the head is parsed: To_Core expands a synonym, so
      --  by the time there is a core type the name has already been
      --  rewritten into whatever it stands for.
      if Context.Environment.Declares (Tok_Text)
        and then Context.Environment.Synonym_Key (Tok_Text) /= ""
      then
         Error (Tok_Text & " is already a type synonym");
         Skip_Declaration;
         return;
      end if;

      declare
         TExpr : constant Leander.Syntax.Types.Reference :=
                   Leander.Parser.Types.Parse_Type_Expression (Context);
         Data  : constant Leander.Core.Types.Reference :=
                   TExpr.To_Core;
      begin

         if Tok /= Tok_Equal then
            Error ("expected '='");
            Skip_Declaration;
            return;
         end if;

         Scan;

         Builder.Start (Data, Is_Newtype => Is_Newtype);

         loop
            if (Tok = Tok_Identifier
                and then Is_Constructor_Operator (Tok_Text))
              or else Tok = Tok_Back_Tick
            then
               Error ("expected a type before the constructor operator");
               while Tok not in Tok_Vertical_Bar | Tok_Semi
                              | Tok_Right_Brace | Tok_End_Of_File
               loop
                  Scan;
               end loop;
            elsif At_Infix_Constructor then
               --  btype conop btype, either side with a strictness flag
               --  (Haskell 2010, section 4.2.1; #249).
               declare
                  Con_Args : Syntax_Type_Vectors.Vector;
               begin
                  Skip_Strictness_Flag;
                  Con_Args.Append
                    (Parser.Types.Parse_Type_Expression (Context));
                  declare
                     Con_Name : constant String :=
                                  Scan_Constructor_Operator;
                  begin
                     Skip_Strictness_Flag;
                     Con_Args.Append
                       (Parser.Types.Parse_Type_Expression (Context));
                     Add_Constructor
                       (Data, Con_Name, Con_Args, [], Infix => True);
                  end;
               end;
            elsif not At_Constructor then
               Error ("expected constructor");
               while Tok not in Tok_Vertical_Bar | Tok_Semi
                              | Tok_Right_Brace | Tok_End_Of_File
               loop
                  Scan;
               end loop;
            else
               declare
                  --  A constructor operator may be declared prefix, in
                  --  parentheses: (:+) Int Int.
                  Con_Name : constant String := Scan_Identifier;
                  Con_Args : Syntax_Type_Vectors.Vector;
                  Labels   : Name_Vectors.Vector;
               begin
                  if Tok = Tok_Left_Brace then
                     Parse_Fields (Con_Args, Labels);
                  else
                     while Parser.Types.At_Atomic_Type
                       or else At_Strictness_Flag
                     loop
                        Skip_Strictness_Flag;
                        Con_Args.Append
                          (Parser.Types.Parse_Atomic_Type (Context));
                     end loop;
                  end if;

                  Add_Constructor
                    (Data, Con_Name, Con_Args,
                     [for Label of Labels => Label],
                     Infix => False);
               end;
            end if;
            if Tok = Tok_Vertical_Bar then
               Scan;
            else
               exit;
            end if;
         end loop;

         --  Every constructor was in error, and has been reported.
         if Con_Count = 0 then
            Skip_Declaration;
            return;
         end if;

         if Is_Newtype and then Con_Count > 1 then
            Error ("a newtype declares exactly one constructor");
         end if;

         if Tok = Tok_Deriving then
            Derived_Loc := Current_Source_Location;
            Scan;

            declare
               procedure Record_Class;

               ------------------
               -- Record_Class --
               ------------------

               procedure Record_Class is
               begin
                  if Derived_Count = Derived_Max then
                     Error ("too many derived classes");
                  else
                     Derived_Count := Derived_Count + 1;
                     Derived_Classes (Derived_Count) :=
                       Leander.Names.To_Leander_Name (Tok_Text);
                  end if;
                  Scan;
               end Record_Class;
            begin
               if Tok = Tok_Left_Paren then
                  Scan;
                  if Tok /= Tok_Right_Paren then
                     loop
                        if not At_Constructor_Name then
                           Error ("expected a class name");
                           exit;
                        end if;
                        Record_Class;
                        exit when Tok /= Tok_Comma;
                        Scan;
                     end loop;
                  end if;
                  if Tok = Tok_Right_Paren then
                     Scan;
                  else
                     Error ("missing ')'");
                  end if;
               elsif At_Constructor_Name then
                  Record_Class;
               else
                  Error ("expected a class name or '('");
               end if;
            end;
         end if;

         Builder.Build;

         Context.Environment.Data_Type (Builder.Data_Type);

         if not Field_Labels.Is_Empty and then not Field_Error then
            Pending_Selectors.Append
              (Selector_Source'(Builder.Data_Type, Declared_At));
         end if;

         for I in 1 .. Derived_Count loop
            declare
               Class_Name : constant String :=
                              Leander.Names.To_String (Derived_Classes (I));
            begin
               if Class_Name = "Eq" then
                  Leander.Syntax.Deriving.Derive_Eq
                    (Context, Derived_Loc, Builder.Data_Type);
               elsif Class_Name = "Ord" then
                  Leander.Syntax.Deriving.Derive_Ord
                    (Context, Derived_Loc, Builder.Data_Type);
               elsif Class_Name = "Show" then
                  Leander.Syntax.Deriving.Derive_Show
                    (Context, Derived_Loc, Builder.Data_Type);
               elsif Class_Name = "Enum" then
                  Leander.Syntax.Deriving.Derive_Enum
                    (Context, Derived_Loc, Builder.Data_Type);
               elsif Class_Name = "Bounded" then
                  Leander.Syntax.Deriving.Derive_Bounded
                    (Context, Derived_Loc, Builder.Data_Type);
               elsif Class_Name = "Read" then
                  Leander.Syntax.Deriving.Derive_Read
                    (Context, Derived_Loc, Builder.Data_Type);
               else
                  Error ("cannot derive " & Class_Name);
               end if;
            end;
         end loop;
      end;

   end Parse_Data_Declaration;

   ------------------------------------
   -- Parse_Type_Synonym_Declaration --
   ------------------------------------

   procedure Parse_Type_Synonym_Declaration
     (Context : Parse_Context'Class)
   is
      Max_Parameters : constant := 16;
      Parameters     : Leander.Core.Varid_Array (1 .. Max_Parameters);
      Count          : Natural := 0;
   begin
      pragma Assert (Tok = Tok_Type);
      Scan;

      if not At_Constructor then
         Error ("expected a type constructor after 'type'");
         Skip_Declaration;
         return;
      end if;

      declare
         Name : constant String := Scan_Identifier;
      begin
         while At_Variable loop
            if Count = Max_Parameters then
               Error ("too many type synonym parameters");
               Skip_Declaration;
               return;
            end if;
            Count := Count + 1;
            Parameters (Count) :=
              Leander.Core.To_Varid (Scan_Identifier);
         end loop;

         if Tok /= Tok_Equal then
            Error ("expected '=' in type synonym declaration");
            Skip_Declaration;
            return;
         end if;

         Scan;

         if Context.Environment.Exists
           (Leander.Names.To_Leander_Name (Name),
            Leander.Environment.Type_Constructor)
         then
            Error (Name & " is already a data type");
            Skip_Declaration;
            return;
         end if;

         --  To_Core expands any synonym the right-hand side names, so what
         --  is stored is always fully expanded.  That is what lets Expand
         --  be a single rewrite rather than an iteration to a fixed point,
         --  and it means a synonym must be declared before it is used.
         declare
            Definition : constant Leander.Core.Types.Reference :=
                           Leander.Parser.Types.Parse_Type_Expression
                             (Context).To_Core;

            function Mentions
              (T : Leander.Core.Types.Reference)
               return Boolean
            is (if T.Is_Application
                then Mentions (T.Left) or else Mentions (T.Right)
                elsif T.Is_Constructor
                then Leander.Core.To_String (T.Constructor.Id) = Name
                else False);

         begin
            --  The right-hand side is expanded before it is stored, so a
            --  synonym naming itself has nothing to expand into and would
            --  otherwise be registered as a definition that goes nowhere.
            if Mentions (Definition) then
               Error ("type synonym " & Name & " is recursive");
               return;
            end if;

            Leander.Core.Type_Synonyms.Add
              (Name       =>
                 Leander.Core.To_Conid
                   (Context.Environment.Canonical_Name (Name)),
               Parameters => Parameters (1 .. Count),
               Definition => Definition);
            Context.Environment.Type_Synonym (Name);
         end;
      end;
   end Parse_Type_Synonym_Declaration;

   ------------------------
   -- Parse_Declarations --
   ------------------------

   procedure Parse_Declarations
     (Context : in out Parse_Context'Class)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty;
      Selectors_From : constant Positive :=
                         Natural (Pending_Selectors.Length) + 1;
      Exports  : Pending_Export_Vectors.Vector;
      Defaults : Pending_Defaults;

      procedure Take_Selectors;
      --  Add the selectors of this module's labelled data types to its
      --  bindings, and forget them.

      --------------------
      -- Take_Selectors --
      --------------------

      procedure Take_Selectors is
      begin
         for I in Selectors_From .. Natural (Pending_Selectors.Length) loop
            Add_Selectors (Bindings, Pending_Selectors (I));
         end loop;
         Pending_Selectors.Set_Length
           (Ada.Containers.Count_Type (Selectors_From - 1));
      end Take_Selectors;

   begin
      loop
         while Tok = Tok_Semi loop
            Scan;
         end loop;
         exit when Tok in Tok_Right_Brace | Tok_End_Of_File;

         if not At_Declaration then
            Error ("expected a declaration");
            Skip_Declaration;
         elsif Leander.Parser.Bindings.At_Binding then
            Leander.Parser.Bindings.Parse_Binding (Context, Bindings);
         elsif Tok = Tok_Foreign then
            declare
               Location : constant Leander.Source.Source_Location :=
                            Current_Source_Location;
            begin
               Scan;
               if Tok = Tok_Import then
                  Scan;
                  Parse_Foreign_Import (Context);
               elsif Tok = Tok_Identifier and then Tok_Text = "export" then
                  Scan;
                  Parse_Foreign_Export (Context, Location, Bindings, Exports);
               else
                  Error ("expected import or export after foreign");
                  Skip_Declaration;
               end if;
            end;
         elsif Tok = Tok_Import then
            Error ("import declarations must precede other declarations");
            Skip_Declaration;
         elsif Tok in Tok_Infix | Tok_Infixl | Tok_Infixr then
            declare
               Assoc    : constant Expressions.Associativity_Type :=
                            (if Tok = Tok_Infixl
                             then Expressions.Left
                             elsif Tok = Tok_Infixr
                             then Expressions.Right
                             else Expressions.None);
               Priority : Expressions.Priority_Range := 0;
            begin
               Scan;
               if Tok /= Tok_Integer_Literal then
                  Error ("expected an integer precedence");
               else
                  declare
                     P : constant Natural :=
                           Natural'Value (Tok_Text);
                  begin
                     if P in 0 .. 9 then
                        Priority := Expressions.Priority_Range (P);
                     else
                        Error ("priority must be in the range 0 .. 9");
                     end if;
                  end;
                  Scan;
               end if;

               Expressions.Add_Fixity
                 (Context, Scan_Identifier, Assoc, Priority);

               while Tok = Tok_Comma loop
                  Scan;
                  if not At_Operator then
                     Error ("operator expected");
                     while Tok not in Tok_Semi | Tok_Right_Brace
                                    | Tok_End_Of_File
                       and then not At_Operator
                     loop
                        Scan;
                     end loop;
                  end if;
                  if At_Operator then
                     Expressions.Add_Fixity
                       (Context, Scan_Identifier, Assoc, Priority);
                  end if;
               end loop;
            end;
         elsif Tok = Tok_Default then
            Parse_Default_Declaration
              (Context, Current_Source_Location, Defaults);
         elsif Tok = Tok_Data then
            Parse_Data_Declaration (Context, Is_Newtype => False);
         elsif Tok = Tok_Newtype then
            Parse_Data_Declaration (Context, Is_Newtype => True);
         elsif Tok = Tok_Type then
            Parse_Type_Synonym_Declaration (Context);
         elsif Tok = Tok_Class then
            Parse_Class_Declaration (Context);
         elsif Tok = Tok_Instance then
            Parse_Instance_Declaration (Context);
         else
            Error ("only bindings are supported");
            Scan;
            Skip_Declaration;
         end if;

         --  A declaration ends at the ";" or "}" that layout implies, or
         --  that is written: anything before it was not parsed.
         if Tok not in Tok_Semi | Tok_Right_Brace | Tok_End_Of_File then
            Error ("unexpected text at the end of a declaration");
            Skip_Declaration;
         end if;
      end loop;
      Take_Selectors;
      --  Before the bindings: an export's type is on record before
      --  anything can link its binding, which forces its result by it.
      Record_Exports (Context, Exports);
      Record_Defaults (Context, Defaults);
      Context.Environment.Bindings (Bindings.To_Core);

   exception
      when Parse_Error =>
         Take_Selectors;
         --  The error has been reported, and the module counts as failed,
         --  but the environment still needs its bindings: elaborating it,
         --  and anything importing it, looks them up (issue #113).  It
         --  gets the ones parsed before the error, or none if even those
         --  cannot be made into a binding group -- a signature whose
         --  equations never arrived, say.
         declare
            Group : Leander.Core.Binding_Groups.Reference;
         begin
            begin
               Group := Bindings.To_Core;
            exception
               when others =>
                  Group := Leander.Syntax.Bindings.Empty.To_Core;
            end;
            Context.Environment.Bindings (Group);
         end;
         raise;
   end Parse_Declarations;

   -------------------------------
   -- Parse_Default_Declaration --
   -------------------------------

   procedure Parse_Default_Declaration
     (Context  : Parse_Context'Class;
      Location : Leander.Source.Source_Location;
      Defaults : in out Pending_Defaults)
   is
      Again : constant Boolean := Defaults.Present;
   begin
      pragma Assert (Tok = Tok_Default);
      Scan;

      if Tok /= Tok_Left_Paren then
         Error ("expected a list of types in parentheses after default");
         Skip_Declaration;
         return;
      end if;
      Scan;

      Defaults.Present := True;
      while Tok /= Tok_Right_Paren loop
         declare
            T : constant Leander.Syntax.Types.Reference :=
                  Leander.Parser.Types.Parse_Type_Expression (Context);
         begin
            if not Again then
               Defaults.Types.Append (T);
            end if;
         end;
         exit when Tok /= Tok_Comma;
         Scan;
      end loop;

      if Tok /= Tok_Right_Paren then
         Error ("missing ')'");
         Skip_Declaration;
         return;
      end if;
      Scan;

      if Again then
         Leander.Source.Error
           (Location, "a module may have only one default declaration");
      else
         Defaults.Location := Location;
      end if;
   end Parse_Default_Declaration;

   --------------------------
   -- Parse_Foreign_Export --
   --------------------------

   procedure Parse_Foreign_Export
     (Context  : Parse_Context'Class;
      Location : Leander.Source.Source_Location;
      Bindings : Leander.Syntax.Bindings.Reference;
      Exports  : in out Pending_Export_Vectors.Vector)
   is

      function Is_Export_Name (Name : String) return Boolean
      is (Name'Length > 0
          and then Name (Name'First) in 'a' .. 'z' | 'A' .. 'Z'
          and then (for all Ch of Name =>
                      Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_'));
      --  What a host can name in any language it is written in.

   begin
      if Tok_Text /= "skit" then
         Error ("only skit exports are supported");
         Skip_Declaration;
         return;
      end if;
      Scan;

      if Tok /= Tok_String_Literal then
         Error ("missing export name");
         Skip_Declaration;
         return;
      end if;

      declare
         Name : constant String := Tok_Text;
      begin
         if not Is_Export_Name (Name) then
            Error ("an export's name is letters, digits and underscores,"
                   & " starting with a letter: """ & Name & """");
            Skip_Declaration;
            return;
         end if;
         Scan;

         if Tok /= Tok_Identifier then
            Error ("missing exported name");
            Skip_Declaration;
            return;
         end if;

         declare
            Entity : constant String := Tok_Text;
         begin
            Scan;
            if Tok /= Tok_Colon_Colon then
               Error ("missing export type");
               Skip_Declaration;
               return;
            end if;
            Scan;

            declare
               Signature : constant Syntax.Qualified_Types.Reference :=
                             Parser.Types.Parse_Qualified_Type_Expression
                               (Context);
               Binding   : constant String :=
                             Leander.Names.Export_Binding (Name);
            begin
               if Signature.Predicates'Length > 0 then
                  Leander.Source.Error
                    (Location,
                     "foreign export """ & Name
                     & """: an export's type has no context");
               elsif (for some Export of Exports =>
                        Leander.Names.To_String (Export.Name) = Name)
               then
                  Leander.Source.Error
                    (Location,
                     "foreign export """ & Name & """ is declared twice");
               else
                  Bindings.Add_Type (Location, Binding, Signature);
                  Bindings.Add_Binding
                    (Location, Binding, [],
                     Syntax.Expressions.Variable (Location, Entity));
                  Exports.Append
                    (Pending_Export'
                       (Location  => Location,
                        Name      => Leander.Names.To_Leander_Name (Name),
                        Signature => Signature));
               end if;
            end;
         end;
      end;
   end Parse_Foreign_Export;

   --------------------------
   -- Parse_Foreign_Import --
   --------------------------

   procedure Parse_Foreign_Import
     (Context : Parse_Context'Class)
   is
      Import_Type  : constant String := Tok_Text;
   begin

      if Import_Type /= "skit" then
         Error ("only skit imports are supported");
      end if;

      Scan;

      if Tok = Tok_String_Literal then
         declare
            Foreign_Name : constant String := Tok_Text;
         begin
            Scan;

            if Tok = Tok_Identifier then
               declare
                  Local_Name : constant String := Tok_Text;
               begin
                  Scan;
                  if Tok = Tok_Colon_Colon then
                     Scan;
                     declare
                        Local_Type : constant Syntax.Types.Reference :=
                                       Parser.Types.Parse_Type_Expression
                                         (Context);
                     begin
                        Context.Environment.Foreign_Import
                          (Local_Name, Foreign_Name,
                           Local_Type.To_Core);
                     end;
                  else
                     Error ("missing import type");
                  end if;
               end;
            else
               Error ("missing name");
            end if;
         end;
      else
         Error ("missing local name");
      end if;
   end Parse_Foreign_Import;

   --------------------------------
   -- Parse_Instance_Declaration --
   --------------------------------

   procedure Parse_Instance_Declaration
     (Context : in out Parse_Context'Class)
   is
   begin
      pragma Assert (Tok = Tok_Instance);
      Scan;

      declare
         --  A context is either parenthesised or a single "C a =>"
         --  without parentheses (#215); "C T" with no "=>" after it is
         --  the instance itself.
         Constraint : constant Leander.Core.Predicates.Predicate_Array :=
                        (if Leander.Parser.Types.At_Context (Context)
                         then Leander.Parser.Types.Parse_Constraint (Context)
                         else []);
      begin
         if Tok /= Tok_Identifier
           or else not At_Constructor
         then
            Error ("missing class name");
            Skip_Declaration;
            return;
         end if;

         if not Context.Environment.Exists
           (Leander.Names.To_Leander_Name (Tok_Text),
            Leander.Environment.Class_Binding)
         then
            Error ("unknown class: " & Tok_Text);
         end if;

         declare
            Class_Name    : constant String := Scan_Identifier;
            Instance_Type : constant Leander.Syntax.Types.Reference :=
                              Parser.Types.Parse_Type_Expression (Context);
         begin
            --  "where" and the bindings after it are optional (Haskell
            --  2010, section 4.3.2): an instance can take every method
            --  from the class's defaults. Without one, the next
            --  declaration starts here (#189).
            if Tok /= Tok_Where
              and then Tok not in Tok_Semi | Tok_Right_Brace
                                | Tok_End_Of_File
            then
               Error ("missing 'where'");
               Skip_Declaration;
               return;
            end if;

            declare
               Bindings    : constant Leander.Syntax.Bindings.Reference :=
                               Leander.Syntax.Bindings.Empty
                                 (Leander.Core.Instance_Context, Constraint);
            begin
               if Tok = Tok_Where then
                  Scan;
                  Leander.Parser.Bindings.Parse_Binding_Block
                    (Context, Bindings);
               end if;

               --  Any method this instance omits falls back, at
               --  elaboration time, to the class's own generically
               --  compiled default (Leander.Environment.Type_Class /
               --  Elaborate_Instance) if it has one -- no AST splicing
               --  needed here, so this works identically whether the
               --  class came from source or from a .skix image.

               Context.Environment.Type_Instance
                 (Class_Id      => Core.To_Conid (Class_Name),
                  Constraints   => Constraint,
                  Instance_Type => Instance_Type.To_Core,
                  Bindings      => Bindings.To_Core);
            end;
         end;
      end;
   end Parse_Instance_Declaration;

   ----------------------
   -- Skip_Declaration --
   ----------------------

   procedure Skip_Declaration is
   begin
      Skip_Item;
   end Skip_Declaration;

   ---------------------
   -- Record_Defaults --
   ---------------------

   procedure Record_Defaults
     (Context  : Parse_Context'Class;
      Defaults : Pending_Defaults)
   is
      Types : Leander.Core.Types.Type_Array
        (1 .. Natural (Defaults.Types.Length)) :=
          [others => Leander.Core.Types.T_Int];
      Last  : Natural := 0;
   begin
      if not Defaults.Present then
         return;
      end if;

      for Item of Defaults.Types loop
         declare
            T : constant Leander.Core.Types.Reference := Item.To_Core;
         begin
            if Leander.Host_Types.Has_Variable (T)
              or else not Context.Environment.Entails
                ([], Leander.Core.Predicates.Predicate
                       (Leander.Core.To_Conid ("Num"), T))
            then
               Leander.Source.Error
                 (Defaults.Location,
                  "default: " & T.Show & " is not an instance of Num");
            else
               Last := Last + 1;
               Types (Last) := T;
            end if;
         end;
      end loop;
      Context.Environment.Set_Default_Types (Types (1 .. Last));
   end Record_Defaults;

   --------------------
   -- Record_Exports --
   --------------------

   procedure Record_Exports
     (Context : Parse_Context'Class;
      Exports : Pending_Export_Vectors.Vector)
   is
      use Leander.Core.Types;

      function Has_Variable (T : Reference) return Boolean
        renames Leander.Host_Types.Has_Variable;

      function Is_Export_Type (T : Reference) return Boolean
        renames Leander.Host_Types.Is_Export_Type;

   begin
      for Export of Exports loop
         declare
            Name : constant String := Leander.Names.To_String (Export.Name);
            T    : constant Reference := Export.Signature.Get_Type.To_Core;
         begin
            if Has_Variable (T) then
               Leander.Source.Error
                 (Export.Location,
                  "foreign export """ & Name & """: " & T.Show
                  & " has a type variable");
            elsif not Is_Export_Type (T) then
               Leander.Source.Error
                 (Export.Location,
                  "foreign export """ & Name & """: " & T.Show
                  & " is not a type a host can exchange");
            elsif Context.Environment.Has_Foreign_Export (Name) then
               Leander.Source.Error
                 (Export.Location,
                  "foreign export """ & Name & """ is already declared by "
                  & Context.Environment.Foreign_Export_Module (Name));
            else
               Context.Environment.Foreign_Export
                 (Name, Leander.Names.Export_Binding (Name), T);
            end if;
         end;
      end loop;
   end Record_Exports;

end Leander.Parser.Declarations;
