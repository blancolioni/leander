with Leander.Core.Expressions;
with Leander.Core.Literals;
with Leander.Core.Type_Classes;

package body Leander.Core.Alts.Compiler is

   procedure Add_Alts
     (This     : in out Builder'Class;
      Pat_Type : Leander.Core.Types.Reference;
      Alts     : Reference_Array)
     with Pre => Alts'Length > 0;

   ---------
   -- Add --
   ---------

   procedure Add
     (This : in out Builder'Class;
      Alts : Reference_Array)
   is
      Alt      : constant Leander.Core.Alts.Reference := Alts (Alts'First);
   begin
      if not Alt.Has_Pattern then
         This.Con_Dfl :=
           (Con_Pat_Expr'
              (Pat  => null,
               Expr => Nullable_Expression (Alt.Expr)));
      else
         This.Add_Alts
           (This.Context.Get_Type (Alts (Alts'First).Pat)
            .all.Apply (This.Context.Current_Substitution),
            Alts => Alts);
      end if;
   end Add;

   --------------
   -- Add_Alts --
   --------------

   procedure Add_Alts
     (This     : in out Builder'Class;
      Pat_Type : Leander.Core.Types.Reference;
      Alts     : Reference_Array)
   is
      First_Alt : constant Reference := Alts (Alts'First);
      Literal   : constant Boolean :=
                    (for some Alt of Alts =>
                       Alt.Pat.Is_Literal
                       and then (Alt.Pat.Literal.Is_Integer
                                 or else Alt.Pat.Literal.Is_Float));
   begin
      --  Integer literal patterns at a type other than Int: they are
      --  overloaded, so the type may be a variable here (#82).  Or
      --  floating literal patterns, at Double, perhaps with integer ones
      --  among them (#85).
      if Literal
        and then not (Pat_Type.Is_Constructor
                      and then Pat_Type.Head = To_Conid ("Int"))
      then
         This.Compare_Mode := True;
         This.Literal_Type := Pat_Type;
         for Alt of Alts loop
            declare
               Pat  : constant Nullable_Pattern_Reference := Alt.Pat;
            begin
               if Pat.Is_Variable then
                  This.Con_Dfl := (Nullable_Pattern (Pat),
                                   Nullable_Expression (Alt.Expr));
                  exit;
               end if;

               This.Con_Pats.Append
                 (Con_Pat_Expr'
                    (Nullable_Pattern (Pat),
                     Nullable_Expression (Alt.Expr)));
            end;
         end loop;

      elsif Pat_Type.Is_Variable then
         This.Con_Dfl := (Nullable_Pattern (First_Alt.Pat),
                          Nullable_Expression (First_Alt.Expr));
      elsif Pat_Type.Is_Constructor
        and then Pat_Type.Head in To_Conid ("Int") | To_Conid ("Char")
      then
         --  Int and Char literals are both compared with the primitive
         --  (#190).
         This.Compare_Mode := True;
         This.Literal_Type := Pat_Type;
         for Alt of Alts loop
            declare
               Pat  : constant Nullable_Pattern_Reference := Alt.Pat;
            begin
               if Pat.Is_Variable then
                  This.Con_Dfl := (Nullable_Pattern (Pat),
                                   Nullable_Expression (Alt.Expr));
                  exit;
               end if;

               This.Con_Pats.Append
                 (Con_Pat_Expr'
                    (Nullable_Pattern (Pat),
                     Nullable_Expression (Alt.Expr)));
            end;
         end loop;

      else
         declare
            Con : constant Leander.Core.Conid := Pat_Type.Head;
            pragma Assert
              (This.Env.Reaches
                 (Leander.Names.Leander_Name (Con),
                  Leander.Environment.Type_Constructor),
               "undefined constructor: "
               & Leander.Core.To_String (Con)
               & " in pat type "
               & Pat_Type.Show);
            DT  : constant Leander.Data_Types.Reference :=
                    This.Env.Data_Type (Con);
         begin
            This.DT := DT;
            This.Newtype_Mode := DT.Is_Newtype;
            for I in 1 .. DT.Constructor_Count loop
               This.Con_Pats.Append
                 (Con_Pat_Expr'(null, null));
            end loop;

            for Alt of Alts loop
               declare
                  Pat  : constant Nullable_Pattern_Reference := Alt.Pat;
               begin
                  if Pat.Is_Variable then
                     This.Con_Dfl := (Nullable_Pattern (Pat),
                                      Nullable_Expression (Alt.Expr));
                     exit;
                  end if;

                  declare
                     Pat_Con  : constant Leander.Core.Conid :=
                                  Pat.Constructor;
                     Index    : constant Natural :=
                                  DT.Constructor_Index (Pat_Con);
                  begin
                     if Index = 0 then
                        raise Constraint_Error with
                          "no such constructor " & Core.To_String (Pat_Con)
                          & " for type " & Core.To_String (DT.Id);
                     end if;
                     pragma Assert (Index <= This.Con_Pats.Last_Index);
                     if This.Con_Pats (Index).Expr = null then
                        This.Con_Pats (Index) :=
                          (Nullable_Pattern (Pat),
                           Nullable_Expression (Alt.Expr));
                     end if;
                  end;
               end;
            end loop;
         end;
      end if;
   end Add_Alts;
   --------------
   -- Add_Name --
   --------------

   procedure Add_Name
     (This : in out Builder'Class;
      Name : Varid)
   is
   begin
      This.Names.Append (Name);
   end Add_Name;

   -----------------
   -- Raise_Error --
   -----------------

   function Raise_Error (Message : String) return Leander.Calculus.Tree is
      use Leander.Calculus;
      Chars : Tree :=
                Apply (Apply (Symbol ("#errorChar"),
                              Number (Match_Failure_Mark)),
                       Number (0));
   begin
      --  #errorChar's arguments are strict, so the innermost call -- the
      --  mark, then the first character -- is the first to run.
      for Ch of Message loop
         Chars :=
           Apply
             (Apply (Symbol ("#errorChar"), Number (Character'Pos (Ch))),
              Chars);
      end loop;
      return Apply (Symbol ("#errorRaise"), Chars);
   end Raise_Error;

   -------------------------
   -- Set_Failure_Message --
   -------------------------

   procedure Set_Failure_Message
     (This    : in out Builder'Class;
      Message : String)
   is
   begin
      This.Failure := Ada.Strings.Unbounded.To_Unbounded_String (Message);
   end Set_Failure_Message;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (This      : in out Builder'Class;
      Context   : Leander.Core.Inference.Inference_Context'Class;
      Env       : Leander.Environment.Constant_Reference)
   is
   begin
      This.Context := Leander.Core.Inference.Inference_Context (Context);
      This.Env := Env;
   end Initialize;

   -----------------
   -- To_Calculus --
   -----------------

   function To_Calculus
     (This : in out Builder'Class)
      return Leander.Calculus.Tree
   is
   begin
      if This.Con_Pats.Is_Empty
        and then This.Con_Dfl.Pat = null
      then
         return This.Con_Dfl.Expr.To_Calculus (This.Context, This.Env);
      end if;

      declare
         use Leander.Calculus;
         V          : constant Leander.Names.Leander_Name :=
                        Leander.Names.New_Name;
         R          : Tree := Symbol (V);
      begin
         if This.Compare_Mode then
            if This.Con_Dfl.Expr = null then
               R := Raise_Error
                 (Ada.Strings.Unbounded.To_String (This.Failure));
            else
               R := This.Con_Dfl.Expr.To_Calculus
                 (This.Context, This.Env);
               if not This.Con_Dfl.Pat.Is_Wildcard then
                  R :=
                    Apply
                      (Lambda
                         (Leander.Names.Leander_Name (This.Con_Dfl.Pat.Variable),
                          R),
                       Symbol (V));
               end if;
            end if;
            if Leander.Core.Types.Equivalent
                 (This.Literal_Type, Leander.Core.Types.T_Int)
              or else Leander.Core.Types.Equivalent
                (This.Literal_Type, Leander.Core.Types.T_Char)
            then
               for Cp of reverse This.Con_Pats loop
                  R :=
                    Apply
                      (Apply
                         (Apply
                            (Apply
                                 (Symbol ("#eq"),
                                  Symbol (V)),
                             Cp.Pat.Literal.To_Calculus),
                          Cp.Expr.To_Calculus (This.Context, This.Env)),
                       R);
               end loop;
            else
               --  (==) <Eq t> v (fromInteger <Num t> n) is a Bool, which
               --  as a Scott encoding chooses between the two branches.  A
               --  floating literal is a Double as it stands.
               declare
                  Eq_P  : constant Leander.Core.Predicates.Instance :=
                            Leander.Core.Predicates.Predicate
                              (To_Conid ("Eq"), This.Literal_Type);
                  Num_P : constant Leander.Core.Predicates.Instance :=
                            Leander.Core.Predicates.Predicate
                              (To_Conid ("Num"), This.Literal_Type);

                  function Literal_Value
                    (Lit : Leander.Core.Literals.Instance)
                     return Tree
                  is (if Lit.Is_Float
                      then Lit.To_Calculus
                      else Apply
                        (Apply
                           (Symbol
                              (Leander.Core.Type_Classes.Method_Selector_Name
                                 (To_Conid ("Num"),
                                  To_Varid ("fromInteger"))),
                            Leander.Core.Expressions.Dictionary
                              (This.Env, Num_P)),
                         Lit.To_Calculus));

               begin
                  for Cp of reverse This.Con_Pats loop
                     R :=
                       Apply
                         (Apply
                            (Apply
                               (Apply
                                  (Apply
                                     (Symbol
                                        (Leander.Core.Type_Classes
                                         .Method_Selector_Name
                                           (To_Conid ("Eq"),
                                            To_Varid ("=="))),
                                      Leander.Core.Expressions.Dictionary
                                        (This.Env, Eq_P)),
                                   Symbol (V)),
                                Literal_Value (Cp.Pat.Literal)),
                             Cp.Expr.To_Calculus (This.Context, This.Env)),
                          R);
                  end loop;
                  This.Context.Save_Predicates ([Eq_P, Num_P]);
               end;
            end if;
         else
            R := Symbol (V);
            for I in 1 .. This.Con_Pats.Last_Index loop
               declare
                  Cp : Con_Pat_Expr renames This.Con_Pats (I);
                  E  : Tree;
               begin
                  if Cp.Expr = null then
                     --  No alternative names this constructor, so this slot
                     --  is filled by the catch-all (or by #error).  The Scott
                     --  encoding applies every branch to exactly that
                     --  constructor's fields, so the filler must bind exactly
                     --  Arity of them -- not one, which silently under-binds
                     --  a nullary slot and over-applies an arity > 1 slot.
                     declare
                        Arity : constant Natural :=
                                  This.DT.Constructor_Arity (I);
                        Fresh : constant Leander.Names.Name_Array
                          (1 .. Arity) :=
                            [for K in 1 .. Arity =>
                               Leander.Names.New_Name];
                     begin
                        if This.Con_Dfl.Expr = null then
                           E := Raise_Error
                             (Ada.Strings.Unbounded.To_String
                                (This.Failure));
                        else
                           E := This.Con_Dfl.Expr.To_Calculus
                             (This.Context, This.Env);

                           --  A named catch-all means the whole scrutinee,
                           --  which this branch has already been taken apart
                           --  into fields.  Put it back together from this
                           --  slot's own constructor and bind the name to
                           --  that.  A wildcard names nothing, so there is
                           --  nothing to rebuild.
                           if not This.Con_Dfl.Pat.Is_Wildcard then
                              declare
                                 Whole : Tree :=
                                   This.DT.Constructor_Calculus (I);
                              begin
                                 for K in 1 .. Arity loop
                                    Whole := Apply (Whole, Symbol (Fresh (K)));
                                 end loop;
                                 E := Apply
                                   (Lambda
                                      (Leander.Names.Leander_Name
                                         (This.Con_Dfl.Pat.Variable),
                                       E),
                                    Whole);
                              end;
                           end if;
                        end if;

                        for K in reverse 1 .. Arity loop
                           E := Lambda (Fresh (K), E);
                        end loop;
                     end;
                  else
                     E := Cp.Expr.To_Calculus (This.Context, This.Env);
                     for Id of reverse Cp.Pat.Con_Arguments loop
                        E := Lambda (Leander.Names.Leander_Name (Id), E);
                     end loop;
                  end if;
                  --  A newtype value is its field: there is no Scott
                  --  encoding to dispatch through, so instead of applying
                  --  the scrutinee to a continuation, apply the single
                  --  alternative directly to the scrutinee.  Its own
                  --  Lambda above binds the field, which is the scrutinee.
                  if This.Newtype_Mode then
                     R := Apply (E, Symbol (V));
                  else
                     R := Apply (R, E);
                  end if;
               end;
            end loop;

         end if;

         R := Lambda (V, R);

         for Name of This.Names loop
            R :=
              Apply
                (Symbol ("Y"),
                 Lambda
                   (Leander.Names.Leander_Name (Name),
                    R));
         end loop;

         return R;
      end;

   end To_Calculus;

end Leander.Core.Alts.Compiler;
