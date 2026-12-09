with Ada.Strings.Fixed;

with Leander.Core;
with Leander.Core.Predicates;
with Leander.Core.Tyvars;
with Leander.Core.Types;

with Leander.Errors;
with Leander.Names;
with Leander.Prelude_Names;

with Leander.Syntax.Bindings;
with Leander.Syntax.Expressions;
with Leander.Syntax.Patterns;

package body Leander.Syntax.Deriving is

   subtype Expression is Leander.Syntax.Expressions.Reference;
   subtype Pattern is Leander.Syntax.Patterns.Reference;
   subtype Pattern_Array is Leander.Syntax.Patterns.Reference_Array;

   --  Building blocks for the generated methods, all at the location of
   --  the deriving clause.

   function Fresh return String
   is (Leander.Names.To_String (Leander.Names.New_Name));

   function Var_Expr
     (Loc  : Leander.Source.Source_Location;
      Name : String)
      return Expression
   is (Leander.Syntax.Expressions.Variable (Loc, Name));

   function Con_Expr
     (Loc  : Leander.Source.Source_Location;
      Name : String)
      return Expression
   is (Leander.Syntax.Expressions.Constructor (Loc, Name));

   function App
     (Loc  : Leander.Source.Source_Location;
      F, X : Expression)
      return Expression
   is (Leander.Syntax.Expressions.Application (Loc, F, X));

   function Prelude_Var
     (Loc  : Leander.Source.Source_Location;
      Name : String)
      return Expression
   is (Var_Expr (Loc, Leander.Prelude_Names.Key (Name)));
   --  The Prelude's Name, whatever the module declares or imports (#222).

   function Prelude_Con
     (Loc  : Leander.Source.Source_Location;
      Name : String)
      return Expression
   is (Con_Expr (Loc, Leander.Prelude_Names.Key (Name)));

   function Op
     (Loc  : Leander.Source.Source_Location;
      Name : String;
      L, R : Expression)
      return Expression
   is (App (Loc, App (Loc, Prelude_Var (Loc, Name), L), R));
   --  The Prelude's operator or function Name applied to L and R.

   function Int_Expr
     (Loc   : Leander.Source.Source_Location;
      Value : Natural)
      return Expression
   is (Leander.Syntax.Expressions.Integer_Literal
         (Loc, Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Left)));

   function String_Expr
     (Loc   : Leander.Source.Source_Location;
      Value : String)
      return Expression
   is (Leander.Syntax.Expressions.String_Literal (Loc, Value));

   function Pat_Var
     (Loc  : Leander.Source.Source_Location;
      Name : String)
      return Pattern
   is (Leander.Syntax.Patterns.Variable (Loc, Name));

   function Pat_Con
     (Loc  : Leander.Source.Source_Location;
      Name : String;
      Args : Pattern_Array)
      return Pattern
   is (Leander.Syntax.Patterns.Constructor (Loc, Name, Args));

   function Prelude_Pat
     (Loc  : Leander.Source.Source_Location;
      Name : String;
      Args : Pattern_Array)
      return Pattern
   is (Pat_Con (Loc, Leander.Prelude_Names.Key (Name), Args));

   function Pat_Int
     (Loc   : Leander.Source.Source_Location;
      Value : Natural)
      return Pattern
   is (Leander.Syntax.Patterns.Integer_Literal
         (Loc, Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Left)));

   function Con_Name
     (DT    : Leander.Data_Types.Reference;
      Index : Positive)
      return String
   is (Leander.Core.To_String (DT.Constructor_Name (Index)));

   function Lex_Name (Text : String) return Leander.Names.Leander_Name
   is (Leander.Names.To_Leander_Name (Text));

   function Is_Operator (Name : String) return Boolean
   is (Name'Length > 0 and then Name (Name'First) = ':');
   --  A constructor operator, such as ":+".

   function Prefix_Name (Name : String) return String
   is (if Is_Operator (Name) then "(" & Name & ")" else Name);
   --  Name as a prefix constructor is written: "(:+)" for ":+".

   function Infix_Name (Name : String) return String
   is (if Is_Operator (Name) then Name else "`" & Name & "`");
   --  Name as an infix constructor is written: "`C`" for "C".

   function Is_Enumeration
     (DT : Leander.Data_Types.Reference)
      return Boolean
   is (for all I in 1 .. DT.Constructor_Count =>
         DT.Constructor_Arity (I) = 0);

   subtype Name_List is Leander.Names.Name_Array;

   function Fresh_Names (Count : Natural) return Name_List
   is ([for I in 1 .. Count => Leander.Names.New_Name]);

   function Image (Name : Leander.Names.Leander_Name) return String
   renames Leander.Names.To_String;

   function Var_Pats
     (Loc   : Leander.Source.Source_Location;
      Names : Name_List)
      return Pattern_Array
   is ([for N of Names => Pat_Var (Loc, Image (N))]);

   procedure Add_Instance
     (Context  : Leander.Parser.Parse_Context'Class;
      Class    : String;
      DT       : Leander.Data_Types.Reference;
      Bindings : Leander.Syntax.Bindings.Reference;
      Context_Class : String);
   --  Add the instance of Class for DT that Bindings define.  Its context
   --  asks Context_Class of each of DT's parameters, or nothing when
   --  Context_Class is empty.

   procedure Not_Derivable
     (Loc     : Leander.Source.Source_Location;
      Class   : String;
      DT      : Leander.Data_Types.Reference;
      Because : String);

   ------------------
   -- Add_Instance --
   ------------------

   procedure Add_Instance
     (Context  : Leander.Parser.Parse_Context'Class;
      Class    : String;
      DT       : Leander.Data_Types.Reference;
      Bindings : Leander.Syntax.Bindings.Reference;
      Context_Class : String)
   is
      Tyvars      : constant Leander.Core.Tyvars.Tyvar_Array :=
                      DT.Applied_Type.Get_Tyvars;
      Constraints : constant Leander.Core.Predicates.Predicate_Array :=
                      (if Context_Class = ""
                       then []
                       else [for Tv of Tyvars =>
                               Leander.Core.Predicates.Predicate
                                 (Context_Class,
                                  Leander.Core.Types.TVar (Tv))]);
   begin
      Context.Environment.Type_Instance
        (Class_Id      => Leander.Core.To_Conid (Class),
         Constraints   => Constraints,
         Instance_Type => DT.Applied_Type,
         Bindings      => Bindings.To_Core);
   end Add_Instance;

   -------------------
   -- Not_Derivable --
   -------------------

   procedure Not_Derivable
     (Loc     : Leander.Source.Source_Location;
      Class   : String;
      DT      : Leander.Data_Types.Reference;
      Because : String)
   is
   begin
      Leander.Errors.Report
        (Leander.Source.Simple_File_Name (Loc),
         Leander.Source.Line_Number (Loc),
         Leander.Source.Column_Number (Loc),
         "cannot derive " & Class & " for "
         & Leander.Core.To_String (DT.Id) & ": " & Because);
   end Not_Derivable;

   ---------------
   -- Derive_Eq --
   ---------------

   procedure Derive_Eq
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
   begin
      for I in 1 .. DT.Constructor_Count loop
         declare
            L_Names  : constant Name_List :=
                         Fresh_Names (DT.Constructor_Arity (I));
            Y_Name   : constant String := Fresh;
            Fn_Name  : constant String := Fresh;
            Inner_Bs : constant Leander.Syntax.Bindings.Reference :=
                         Leander.Syntax.Bindings.Empty;
         begin
            for J in 1 .. DT.Constructor_Count loop
               declare
                  R_Names : constant Name_List :=
                              Fresh_Names (DT.Constructor_Arity (J));
                  Body_E  : Expression;

                  function Field_Equal (K : Positive) return Expression
                  is (Op (Loc, "==",
                          Var_Expr (Loc, Image (L_Names (K))),
                          Var_Expr (Loc, Image (R_Names (K)))));

               begin
                  if I /= J then
                     Body_E := Prelude_Con (Loc, "False");
                  elsif L_Names'Length = 0 then
                     Body_E := Prelude_Con (Loc, "True");
                  else
                     Body_E := Field_Equal (L_Names'Last);
                     for K in reverse 1 .. L_Names'Last - 1 loop
                        Body_E := Op (Loc, "&&", Field_Equal (K), Body_E);
                     end loop;
                  end if;

                  Inner_Bs.Add_Binding
                    (Loc, Fn_Name,
                     [Pat_Con (Loc, Con_Name (DT, J),
                               Var_Pats (Loc, R_Names))],
                     Body_E);
               end;
            end loop;

            Bindings.Add_Binding
              (Loc,
               Leander.Syntax.Bindings.Create_Binding_LHS
                 ("==",
                  [Pat_Con (Loc, Con_Name (DT, I), Var_Pats (Loc, L_Names)),
                   Pat_Var (Loc, Y_Name)]),
               Leander.Syntax.Expressions.Let
                 (Loc, Inner_Bs,
                  App (Loc, Var_Expr (Loc, Fn_Name),
                       Var_Expr (Loc, Y_Name))));
         end;
      end loop;

      declare
         X_Name : constant String := Fresh;
         Y_Name : constant String := Fresh;
      begin
         Bindings.Add_Binding
           (Loc,
            Leander.Syntax.Bindings.Create_Binding_LHS
              ("/=", [Pat_Var (Loc, X_Name), Pat_Var (Loc, Y_Name)]),
            App (Loc, Prelude_Var (Loc, "not"),
                 Op (Loc, "==",
                     Var_Expr (Loc, X_Name), Var_Expr (Loc, Y_Name))));
      end;

      Add_Instance (Context, "Eq", DT, Bindings, "Eq");
   end Derive_Eq;

   ----------------
   -- Derive_Ord --
   ----------------

   procedure Derive_Ord
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
   begin
      --  compare (Ci l1 .. ln) y = let f (Cj r1 .. rm) = ... in f y, where
      --  ... is LT or GT by the constructors' order, or for i = j the
      --  fields' comparisons chained: the first that is not EQ decides.
      for I in 1 .. DT.Constructor_Count loop
         declare
            L_Names  : constant Name_List :=
                         Fresh_Names (DT.Constructor_Arity (I));
            Y_Name   : constant String := Fresh;
            Fn_Name  : constant String := Fresh;
            Then_Cmp : constant String := Fresh;
            Inner_Bs : constant Leander.Syntax.Bindings.Reference :=
                         Leander.Syntax.Bindings.Empty;
         begin
            for J in 1 .. DT.Constructor_Count loop
               declare
                  R_Names : constant Name_List :=
                              Fresh_Names (DT.Constructor_Arity (J));
                  Body_E  : Expression;

                  function Field_Compare (K : Positive) return Expression
                  is (Op (Loc, "compare",
                          Var_Expr (Loc, Image (L_Names (K))),
                          Var_Expr (Loc, Image (R_Names (K)))));

               begin
                  if I < J then
                     Body_E := Prelude_Con (Loc, "LT");
                  elsif I > J then
                     Body_E := Prelude_Con (Loc, "GT");
                  elsif L_Names'Length = 0 then
                     Body_E := Prelude_Con (Loc, "EQ");
                  else
                     Body_E := Field_Compare (L_Names'Last);
                     for K in reverse 1 .. L_Names'Last - 1 loop
                        --  Then_Cmp is the instance's own, not the
                        --  Prelude's, so not Op.
                        Body_E :=
                          App (Loc,
                               App (Loc, Var_Expr (Loc, Then_Cmp),
                                    Field_Compare (K)),
                               Body_E);
                     end loop;
                  end if;

                  Inner_Bs.Add_Binding
                    (Loc, Fn_Name,
                     [Pat_Con (Loc, Con_Name (DT, J),
                               Var_Pats (Loc, R_Names))],
                     Body_E);
               end;
            end loop;

            if DT.Constructor_Arity (I) > 1 then
               --  then EQ o = o; then o _ = o.  The Prelude's own is not
               --  exported, so each instance carries one.
               declare
                  O_Name : constant String := Fresh;
               begin
                  Inner_Bs.Add_Binding
                    (Loc, Then_Cmp,
                     [Prelude_Pat (Loc, "EQ", []), Pat_Var (Loc, O_Name)],
                     Var_Expr (Loc, O_Name));
                  Inner_Bs.Add_Binding
                    (Loc, Then_Cmp,
                     [Pat_Var (Loc, O_Name),
                      Leander.Syntax.Patterns.Wildcard (Loc)],
                     Var_Expr (Loc, O_Name));
               end;
            end if;

            Bindings.Add_Binding
              (Loc,
               Leander.Syntax.Bindings.Create_Binding_LHS
                 ("compare",
                  [Pat_Con (Loc, Con_Name (DT, I), Var_Pats (Loc, L_Names)),
                   Pat_Var (Loc, Y_Name)]),
               Leander.Syntax.Expressions.Let
                 (Loc, Inner_Bs,
                  App (Loc, Var_Expr (Loc, Fn_Name),
                       Var_Expr (Loc, Y_Name))));
         end;
      end loop;

      Add_Instance (Context, "Ord", DT, Bindings, "Ord");
   end Derive_Ord;

   -----------------
   -- Derive_Show --
   -----------------

   procedure Derive_Show
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
   begin
      --  showsPrec _ C = showString "C"
      --  showsPrec d (C x1 .. xn) =
      --    showParen (d > 10)
      --      (showString "C " . showsPrec 11 x1 . showChar ' ' . ...)
      --
      --  and for a constructor declared with field labels,
      --
      --  showsPrec d (C x1 .. xn) =
      --    showParen (d >= 11)
      --      (showString "C {f1 = " . showsPrec 0 x1
      --       . showString ", f2 = " . ... . showString "}")
      for I in 1 .. DT.Constructor_Count loop
         declare
            Name    : constant String := Con_Name (DT, I);
            X_Names : constant Name_List :=
                        Fresh_Names (DT.Constructor_Arity (I));
            Labels  : constant Leander.Names.Name_Array :=
                        DT.Constructor_Labels (I);
            D_Name  : constant String := Fresh;
            Body_E  : Expression;

            function Show_String (Text : String) return Expression
            is (App (Loc, Prelude_Var (Loc, "showString"),
                     String_Expr (Loc, Text)));

         begin
            if DT.Constructor_Is_Infix (I) then
               --  showsPrec d (x1 :+ x2) =
               --    showParen (d > p)
               --      (showsPrec (p + 1) x1 . showString " :+ "
               --       . showsPrec (p + 1) x2)
               --
               --  where p is the operator's precedence (section 11.4).
               declare
                  P : constant Natural :=
                        Leander.Parser.Operator_Priority (Context, Name);
               begin
                  Body_E :=
                    Op (Loc, "showParen",
                        Op (Loc, ">", Var_Expr (Loc, D_Name),
                            Int_Expr (Loc, P)),
                        Op (Loc, ".",
                            Op (Loc, "showsPrec", Int_Expr (Loc, P + 1),
                                Var_Expr (Loc, Image (X_Names (1)))),
                            Op (Loc, ".",
                                Show_String (" " & Infix_Name (Name) & " "),
                                Op (Loc, "showsPrec", Int_Expr (Loc, P + 1),
                                    Var_Expr (Loc, Image (X_Names (2)))))));
               end;
            elsif X_Names'Length = 0 then
               Body_E := Show_String (Prefix_Name (Name));
            elsif Labels'Length > 0 then
               Body_E := Show_String ("}");
               for K in reverse X_Names'Range loop
                  Body_E :=
                    Op (Loc, ".",
                        Show_String
                          ((if K = X_Names'First
                            then Prefix_Name (Name) & " {"
                            else ", ")
                           & Leander.Names.To_String (Labels (K)) & " = "),
                        Op (Loc, ".",
                            Op (Loc, "showsPrec", Int_Expr (Loc, 0),
                                Var_Expr (Loc, Image (X_Names (K)))),
                            Body_E));
               end loop;
               Body_E :=
                 Op (Loc, "showParen",
                     Op (Loc, ">=", Var_Expr (Loc, D_Name),
                         Int_Expr (Loc, 11)),
                     Body_E);
            else
               Body_E :=
                 Op (Loc, "showsPrec", Int_Expr (Loc, 11),
                     Var_Expr (Loc, Image (X_Names (X_Names'Last))));
               for K in reverse 1 .. X_Names'Last - 1 loop
                  Body_E :=
                    Op (Loc, ".",
                        Op (Loc, "showsPrec", Int_Expr (Loc, 11),
                            Var_Expr (Loc, Image (X_Names (K)))),
                        Op (Loc, ".",
                            App (Loc, Prelude_Var (Loc, "showString"),
                                 String_Expr (Loc, " ")),
                            Body_E));
               end loop;
               Body_E :=
                 Op (Loc, "showParen",
                     Op (Loc, ">", Var_Expr (Loc, D_Name), Int_Expr (Loc, 10)),
                     Op (Loc, ".",
                         App (Loc, Prelude_Var (Loc, "showString"),
                              String_Expr (Loc, Prefix_Name (Name) & " ")),
                         Body_E));
            end if;

            Bindings.Add_Binding
              (Loc,
               Leander.Syntax.Bindings.Create_Binding_LHS
                 ("showsPrec",
                  [(if X_Names'Length = 0
                    then Leander.Syntax.Patterns.Wildcard (Loc)
                    else Pat_Var (Loc, D_Name)),
                   Pat_Con (Loc, Name, Var_Pats (Loc, X_Names))]),
               Body_E);
         end;
      end loop;

      Add_Instance (Context, "Show", DT, Bindings, "Show");
   end Derive_Show;

   -----------------
   -- Derive_Enum --
   -----------------

   procedure Derive_Enum
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
      Count    : constant Natural := DT.Constructor_Count;
   begin
      if not Is_Enumeration (DT) then
         Not_Derivable (Loc, "Enum", DT, "a constructor has fields");
         return;
      end if;

      --  fromEnum Ci = i, and toEnum i = Ci, counting from 0.
      for I in 1 .. Count loop
         Bindings.Add_Binding
           (Loc, "fromEnum", [Pat_Con (Loc, Con_Name (DT, I), [])],
            Int_Expr (Loc, I - 1));
      end loop;

      for I in 1 .. Count loop
         Bindings.Add_Binding
           (Loc, "toEnum", [Pat_Int (Loc, I - 1)],
            Con_Expr (Loc, Con_Name (DT, I)));
      end loop;

      Bindings.Add_Binding
        (Loc, "toEnum", [Leander.Syntax.Patterns.Wildcard (Loc)],
         App (Loc, Prelude_Var (Loc, "error"),
              String_Expr
                (Loc,
                 "toEnum: no " & Leander.Core.To_String (DT.Id)
                 & " has that number")));

      --  enumFrom x = enumFromTo x Last
      declare
         X_Name : constant String := Fresh;
      begin
         Bindings.Add_Binding
           (Loc, "enumFrom", [Pat_Var (Loc, X_Name)],
            Op (Loc, "enumFromTo", Var_Expr (Loc, X_Name),
                Con_Expr (Loc, Con_Name (DT, Count))));
      end;

      --  enumFromThen x y = enumFromThenTo x y (limit (fromEnum y >=
      --  fromEnum x)), where limit True = Last and limit False = First:
      --  counting up stops at the last constructor, counting down at the
      --  first.
      declare
         X_Name   : constant String := Fresh;
         Y_Name   : constant String := Fresh;
         Limit    : constant String := Fresh;
         Inner_Bs : constant Leander.Syntax.Bindings.Reference :=
                      Leander.Syntax.Bindings.Empty;
      begin
         Inner_Bs.Add_Binding
           (Loc, Limit, [Prelude_Pat (Loc, "True", [])],
            Con_Expr (Loc, Con_Name (DT, Count)));
         Inner_Bs.Add_Binding
           (Loc, Limit, [Prelude_Pat (Loc, "False", [])],
            Con_Expr (Loc, Con_Name (DT, 1)));
         Bindings.Add_Binding
           (Loc, "enumFromThen",
            [Pat_Var (Loc, X_Name), Pat_Var (Loc, Y_Name)],
            Leander.Syntax.Expressions.Let
              (Loc, Inner_Bs,
               App (Loc,
                    Op (Loc, "enumFromThenTo",
                        Var_Expr (Loc, X_Name), Var_Expr (Loc, Y_Name)),
                    App (Loc, Var_Expr (Loc, Limit),
                         Op (Loc, ">=",
                             App (Loc, Prelude_Var (Loc, "fromEnum"),
                                  Var_Expr (Loc, Y_Name)),
                             App (Loc, Prelude_Var (Loc, "fromEnum"),
                                  Var_Expr (Loc, X_Name)))))));
      end;

      Add_Instance (Context, "Enum", DT, Bindings, "");
   end Derive_Enum;

   --------------------
   -- Derive_Bounded --
   --------------------

   procedure Derive_Bounded
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
   begin
      if Is_Enumeration (DT) then
         Bindings.Add_Binding
           (Loc, "minBound", [], Con_Expr (Loc, Con_Name (DT, 1)));
         Bindings.Add_Binding
           (Loc, "maxBound", [],
            Con_Expr (Loc, Con_Name (DT, DT.Constructor_Count)));
         Add_Instance (Context, "Bounded", DT, Bindings, "");

      elsif DT.Constructor_Count = 1 then
         --  minBound = C minBound .. minBound, and so for maxBound.
         declare
            procedure Add_Bound (Bound : String);

            ---------------
            -- Add_Bound --
            ---------------

            procedure Add_Bound (Bound : String) is
               Value : Expression := Con_Expr (Loc, Con_Name (DT, 1));
            begin
               for K in 1 .. DT.Constructor_Arity (1) loop
                  Value := App (Loc, Value, Var_Expr (Loc, Bound));
               end loop;
               Bindings.Add_Binding (Loc, Bound, [], Value);
            end Add_Bound;

         begin
            Add_Bound ("minBound");
            Add_Bound ("maxBound");
         end;
         Add_Instance (Context, "Bounded", DT, Bindings, "Bounded");

      else
         Not_Derivable
           (Loc, "Bounded", DT,
            "it has more than one constructor, and one of them has fields");
      end if;
   end Derive_Bounded;

   -----------------
   -- Derive_Read --
   -----------------

   procedure Derive_Read
     (Context : Leander.Parser.Parse_Context'Class;
      Loc     : Leander.Source.Source_Location;
      DT      : Leander.Data_Types.Reference)
   is
      Bindings : constant Leander.Syntax.Bindings.Reference :=
                   Leander.Syntax.Bindings.Empty
                     (Leander.Core.Instance_Context, []);
      D_Name   : constant String := Fresh;
      R_Name   : constant String := Fresh;

      function Lambda
        (Name : String;
         Body_E : Expression)
         return Expression
      is (Leander.Syntax.Expressions.Lambda
            (Loc, Pat_Var (Loc, Name), Body_E));

      function Bind (M : Expression; Name : String; K : Expression)
        return Expression
      is (Op (Loc, ">>=", M, Lambda (Name, K)));
      --  M >>= \Name -> K, in the list monad.

      function Field
        (Selector : String;
         Name     : String)
         return Expression
      is (App (Loc, Prelude_Var (Loc, Selector), Var_Expr (Loc, Name)));

      function Alternative (I : Positive) return Expression;
      --  readParen (d > 10) (\r' -> ...) r for the I'th constructor:
      --
      --    filter (\p -> fst p == "C") (lex r')
      --      >>= \p  -> readsPrec 11 (snd p)
      --      >>= \q1 -> ...
      --      >>= \qn -> return (C (fst q1) .. (fst qn), snd qn)
      --
      --  Only names the Prelude exports, and lambdas over plain variables,
      --  since the instance is compiled in the module that derives it: a
      --  filter stands for a test, and fst and snd for a tuple pattern.

      -----------------
      -- Alternative --
      -----------------

      function Record_Alternative (I : Positive) return Expression;
      --  readParen (d > 11) (\r' -> ...) r for the I'th constructor, which
      --  has field labels: lexing "C", "{", then for each field its label,
      --  "=" and readsPrec 0 of its value, each followed by "," but the
      --  last, which is followed by "}".

      ------------------------
      -- Record_Alternative --
      ------------------------

      function Record_Alternative (I : Positive) return Expression is
         Name    : constant String := Con_Name (DT, I);
         Labels  : constant Leander.Names.Name_Array :=
                     DT.Constructor_Labels (I);
         Arity   : constant Positive := Labels'Length;
         Steps   : constant Positive := 2 + 4 * Arity;
         Inner_R : constant String := Fresh;
         S_Names : constant Name_List := Fresh_Names (Steps);
         Value   : Expression := Con_Expr (Loc, Name);
         Chain   : Expression;

         function Field_Step (Step : Positive) return Natural
         is (if Step > 2 and then (Step - 2) mod 4 = 3
             then (Step - 2) / 4 + 1
             else 0);
         --  Which field's value Step reads, or 0 if it lexes a token.

         function Token (Step : Positive) return String
         is (if Step = 1 then Name
             elsif Step = 2 then "{"
             else (case (Step - 2) mod 4 is
                      when 1 => Leander.Names.To_String
                                  (Labels (Labels'First + (Step - 3) / 4)),
                      when 2 => "=",
                      when others =>
                        (if Step = Steps then "}" else ",")));

      begin
         for Step in 1 .. Steps loop
            if Field_Step (Step) > 0 then
               Value :=
                 App (Loc, Value, Field ("fst", Image (S_Names (Step))));
            end if;
         end loop;

         Chain :=
           App (Loc, Prelude_Var (Loc, "return"),
                App (Loc, App (Loc, Con_Expr (Loc, "(,)"), Value),
                     Field ("snd", Image (S_Names (Steps)))));

         for Step in reverse 1 .. Steps loop
            declare
               Input : constant Expression :=
                         (if Step = 1 then Var_Expr (Loc, Inner_R)
                          else Field ("snd", Image (S_Names (Step - 1))));
               P_Name : constant String := Fresh;
            begin
               Chain :=
                 Bind ((if Field_Step (Step) > 0
                        then Op (Loc, "readsPrec", Int_Expr (Loc, 0), Input)
                        else Op (Loc, "filter",
                                 Lambda (P_Name,
                                         Op (Loc, "==",
                                             Field ("fst", P_Name),
                                             String_Expr
                                               (Loc, Token (Step)))),
                                 App (Loc, Prelude_Var (Loc, "lex"), Input))),
                       Image (S_Names (Step)),
                       Chain);
            end;
         end loop;

         return App
           (Loc,
            Op (Loc, "readParen",
                Op (Loc, ">", Var_Expr (Loc, D_Name), Int_Expr (Loc, 11)),
                Lambda (Inner_R, Chain)),
            Var_Expr (Loc, R_Name));
      end Record_Alternative;

      function Alternative (I : Positive) return Expression is
         Name    : constant String := Con_Name (DT, I);
         Arity   : constant Natural := DT.Constructor_Arity (I);
         Infix   : constant Boolean := DT.Constructor_Is_Infix (I);
         P       : constant Natural :=
                     (if Infix
                      then Leander.Parser.Operator_Priority (Context, Name)
                      else 10);

         --  The constructor's name as the Prelude's lex splits it: "C",
         --  "(", ":+", ")" for a prefix ":+", or "`", "C", "`" for an
         --  infix "C".
         Name_Tokens : constant Name_List :=
                         (if Infix and then not Is_Operator (Name)
                          then [Lex_Name ("`"), Lex_Name (Name),
                                Lex_Name ("`")]
                          elsif not Infix and then Is_Operator (Name)
                          then [Lex_Name ("("), Lex_Name (Name),
                                Lex_Name (")")]
                          else [1 => Lex_Name (Name)]);

         --  Each step lexes a token of the name, or reads a field: the
         --  name and then the fields, or for an infix constructor the
         --  first field, the name and the second.
         Steps   : constant Positive := Name_Tokens'Length + Arity;

         function Field_Of (Step : Positive) return Natural
         is (if Infix
             then (if Step = 1 then 1
                   elsif Step = Steps then 2
                   else 0)
             elsif Step > Name_Tokens'Length
             then Step - Name_Tokens'Length
             else 0);
         --  Which field Step reads, or 0 if it lexes a token.

         function Token_Of (Step : Positive) return String
         is (Leander.Names.To_String
               (Name_Tokens (Name_Tokens'First
                             + (if Infix then Step - 2 else Step - 1))));

         Inner_R : constant String := Fresh;
         S_Names : constant Name_List := Fresh_Names (Steps);
         Value   : Expression := Con_Expr (Loc, Name);
         Chain   : Expression;
      begin
         if Arity > 0 and then DT.Constructor_Labels (I)'Length > 0 then
            return Record_Alternative (I);
         end if;

         for Step in 1 .. Steps loop
            if Field_Of (Step) > 0 then
               Value :=
                 App (Loc, Value, Field ("fst", Image (S_Names (Step))));
            end if;
         end loop;

         Chain :=
           App (Loc, Prelude_Var (Loc, "return"),
                App (Loc, App (Loc, Con_Expr (Loc, "(,)"), Value),
                     Field ("snd", Image (S_Names (Steps)))));

         for Step in reverse 1 .. Steps loop
            declare
               Input  : constant Expression :=
                          (if Step = 1 then Var_Expr (Loc, Inner_R)
                           else Field ("snd", Image (S_Names (Step - 1))));
               P_Name : constant String := Fresh;
            begin
               Chain :=
                 Bind ((if Field_Of (Step) > 0
                        then Op (Loc, "readsPrec", Int_Expr (Loc, P + 1),
                                 Input)
                        else Op (Loc, "filter",
                                 Lambda (P_Name,
                                         Op (Loc, "==",
                                             Field ("fst", P_Name),
                                             String_Expr
                                               (Loc, Token_Of (Step)))),
                                 App (Loc, Prelude_Var (Loc, "lex"), Input))),
                       Image (S_Names (Step)),
                       Chain);
            end;
         end loop;

         return App
           (Loc,
            Op (Loc, "readParen",
                (if Arity = 0
                 then Prelude_Con (Loc, "False")
                 else Op (Loc, ">", Var_Expr (Loc, D_Name),
                          Int_Expr (Loc, P))),
                Lambda (Inner_R, Chain)),
            Var_Expr (Loc, R_Name));
      end Alternative;

      Alternatives : Expression := Alternative (DT.Constructor_Count);
   begin
      for I in reverse 1 .. DT.Constructor_Count - 1 loop
         Alternatives := Op (Loc, "++", Alternative (I), Alternatives);
      end loop;

      Bindings.Add_Binding
        (Loc, "readsPrec",
         [Pat_Var (Loc, D_Name), Pat_Var (Loc, R_Name)],
         Alternatives);

      Add_Instance (Context, "Read", DT, Bindings, "Read");
   end Derive_Read;

end Leander.Syntax.Deriving;
