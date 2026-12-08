with Ada.Exceptions;
with Leander.Core.Binding_Groups.Inference;
with Leander.Core.Predicates;
with Leander.Core.Qualified_Types;
with Leander.Core.Schemes;
with Leander.Core.Substitutions;
with Leander.Core.Type_Env;
with Leander.Core.Types.Unification;

package body Leander.Core.Expressions.Inference is

   -----------
   -- Infer --
   -----------

   procedure Infer
     (Context    : in out Leander.Core.Inference.Inference_Context'Class;
      Expression : Reference)
   is
      procedure Bind
        (Expr : Reference;
         Ty   : Core.Types.Reference);

      procedure Bind
        (Expr : Reference;
         QT   : Core.Qualified_Types.Reference);

      function Binding
        (Expr : Reference)
         return Core.Types.Reference;

      function TI
        (E   : Reference)
         return Leander.Core.Substitutions.Instance'Class;

      ----------
      -- Bind --
      ----------

      procedure Bind
        (Expr : Reference;
         QT   : Core.Qualified_Types.Reference)
      is
      begin
         Context.Save_Predicates (QT.Predicates);
         Bind (Expr, QT.Get_Type);
         Expr.Set_Qualified_Type (QT);
      end Bind;

      ----------
      -- Bind --
      ----------

      procedure Bind
        (Expr : Reference;
         Ty   : Core.Types.Reference)
      is
      begin
         Context.Bind (Expr, Ty);
      end Bind;

      -------------
      -- Binding --
      -------------

      function Binding
        (Expr : Reference)
         return Core.Types.Reference
      is
      begin
         return Context.Binding (Expr);
      exception
         when others =>
            --  With the context failed already, there is no binding
            --  because of the failure reported then.
            if Context.OK then
               Context.Error (Expr.all, "binding not found: " & Expr.Show);
            end if;
            raise;
      end Binding;

      --------
      -- TI --
      --------

      function TI
        (E   : Reference)
         return Leander.Core.Substitutions.Instance'Class
      is
      begin
         case E.Tag is
            when EVar =>
               declare
                  use Leander.Core.Type_Env;
                  Sigma : constant Nullable_Scheme_Reference :=
                            Context.Type_Env.Lookup
                              (Leander.Names.Leander_Name (E.Var_Id));
               begin
                  if Sigma = null then
                     Context.Error
                       (E.all, "unbound variable: " & To_String (E.Var_Id));
                     return Substitutions.Empty;
                  else
                     declare
                        Q : constant Core.Qualified_Types.Reference :=
                              Sigma.Fresh_Instance;
                     begin
                        Bind (E, Q);
                        return Substitutions.Empty;
                     end;
                  end if;
               end;
            when ECon =>
               declare
                  use Leander.Core.Type_Env;
                  Sigma : constant Nullable_Scheme_Reference :=
                            Context.Type_Env.Lookup
                              (Leander.Names.Leander_Name (E.Con_Id));
               begin
                  if Sigma = null then
                     Context.Error
                       (E.all, "unbound constructor: " & To_String (E.Con_Id));
                     return Substitutions.Empty;
                  else
                     declare
                        Q : constant Core.Qualified_Types.Reference :=
                              Sigma.Fresh_Instance;
                     begin
                        Bind (E, Q);
                        return Substitutions.Empty;
                     end;
                  end if;
               end;
            when ELit =>
               if E.Literal.Is_Integer then
                  --  n is fromInteger n, at whatever Num type the context
                  --  makes it, defaulting to Int when nothing does (#82).
                  declare
                     T : constant Core.Types.Reference :=
                           Core.Types.New_TVar;
                  begin
                     Bind (E,
                           Qualified_Types.Qualified_Type
                             ([Predicates.Predicate (To_Conid ("Num"), T)],
                              T));
                  end;
               else
                  Bind (E, E.Literal.Get_Type);
               end if;
               return Substitutions.Empty;
            when EApp =>
               declare
                  Tv : constant Core.Types.Reference :=
                         Core.Types.New_TVar;
                  S1 : constant Core.Substitutions.Instance'Class :=
                         TI (E.Left);
               begin
                  if S1.Is_Empty then
                     Context.Save_Type_Env;
                  else
                     Context.Save_Type_Env (Context.Type_Env.Apply (S1));
                  end if;

                  declare
                     S2 : constant Core.Substitutions.Instance'Class :=
                            TI (E.Right);
                     S3 : constant Core.Substitutions.Instance'Class :=
                            Core.Types.Unification.Most_General_Unifier
                              (Binding (E.Left).Apply (S2),
                               Core.Types.Fn
                                 (Binding (E.Right), Tv));
                  begin
                     Context.Restore_Type_Env;
                     if Context.OK then
                        Bind (E, Tv.Apply (S3));
                        return S3.Compose (S2).Compose (S1);
                     else
                        --  A failure in E.Left or E.Right, reported there.
                        Context.Add_Error_Context
                          ("in " & E.Show);
                        return Substitutions.Empty;
                     end if;
                  end;
               end;
            when ELam =>
               declare
                  Tv : constant Core.Types.Reference :=
                         Core.Types.New_TVar;
               begin
                  Context.Save_Type_Env
                    (Context.Type_Env.Compose
                       (E.LVar, Schemes.To_Scheme (Tv)));
                  declare
                     S1   : constant Core.Substitutions.Instance'Class :=
                              TI (E.LBody);
                  begin
                     Context.Restore_Type_Env;
                     if Context.OK then
                        Bind (E, Types.Fn (Tv.Apply (S1), Binding (E.LBody)));
                        return S1;
                     else
                        Context.Add_Error_Context
                          ("in " & E.Show);
                        return Substitutions.Empty;
                     end if;
                  end;
               end;
            when ELet =>
               Context.Save_Type_Env;
               Core.Binding_Groups.Inference.Infer
                 (Context, E.Let_Bindings);
               Infer (Context, E.Let_Body);
               Context.Restore_Type_Env;
               Bind (E, Binding (E.Let_Body));

            return Substitutions.Empty;
         end case;

      exception
         when Ex : others =>
            --  With the context failed already, this failure follows from
            --  the one reported then.
            if Context.OK then
               Context.Error
                 (E.all, Ada.Exceptions.Exception_Message (Ex));
            end if;
            Context.Add_Error_Context
              ("in " & E.Show);
            return Substitutions.Empty;
      end TI;

      S : constant Leander.Core.Substitutions.Instance'Class :=
            TI (Expression);
   begin
      if Context.OK then
         Context.Save_Substitution (S);
         Context.Set_Result
           (Context.Binding (Expression).Apply (S));
      end if;
   end Infer;

end Leander.Core.Expressions.Inference;
