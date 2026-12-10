with Ada.Exceptions;
with Ada.Strings.Fixed;

with Leander.Core.Alts;
with Leander.Core.Kinds;
with Leander.Core.Type_Classes;
with Leander.Core.Tycons;
with Leander.Core.Types.Unification;
with Leander.Names;

package body Leander.Core.Inference.Defaulting is

   function Is_Numeric (Class : String) return Boolean
   is (Class = "Num" or else Class = "Real" or else Class = "Integral"
       or else Class = "Fractional" or else Class = "Floating"
       or else Class = "RealFrac" or else Class = "RealFloat");

   function Is_Standard (Class : String) return Boolean
   is (Is_Numeric (Class)
       or else Class = "Eq" or else Class = "Ord" or else Class = "Show"
       or else Class = "Read" or else Class = "Enum"
       or else Class = "Bounded" or else Class = "Ix");

   --  The types tried, in order: default (Integer, Double) in the Report,
   --  but Int stands in for Integer until #86, and there is no floating
   --  point (#85), so a Fractional type defaults to the Prelude's
   --  Rational, a Ratio Int (#192).  A type is tried only where it has an
   --  instance of every class, so Rational is never chosen where Int will
   --  do.
   function Defaults return Leander.Core.Types.Type_Array
   is ([Leander.Core.Types.T_Int,
        Leander.Core.Types.Application
          (Leander.Core.Types.TCon
             (Leander.Core.Tycons.Tycon
                (To_Conid ("Ratio"),
                 Leander.Core.Kinds.Kind_Function
                   (Leander.Core.Kinds.Star, Leander.Core.Kinds.Star))),
           Leander.Core.Types.T_Int)]);

   procedure Default_Reduced
     (Context    : in out Inference_Context'Class;
      Predicates : Leander.Core.Predicates.Predicate_Array;
      Keep       : Leander.Core.Tyvars.Tyvar_Array);
   --  As Default_Ambiguous, for predicates already in head-normal form.

   -----------------------
   -- Default_Ambiguous --
   -----------------------

   procedure Default_Ambiguous
     (Context    : in out Inference_Context'Class;
      Predicates : Leander.Core.Predicates.Predicate_Array;
      Keep       : Leander.Core.Tyvars.Tyvar_Array)
   is
      use type Leander.Core.Predicates.Predicate_Array;

      function Reduce (Index : Positive)
                       return Leander.Core.Predicates.Predicate_Array;
      --  Predicates (Index ..), each in head-normal form where an instance
      --  makes it so: the Report defaults after context reduction, so
      --  that Eq [a] counts as Eq a.  One no instance reduces is kept as
      --  it is, and so stops its variables being defaulted.

      ------------
      -- Reduce --
      ------------

      function Reduce (Index : Positive)
                       return Leander.Core.Predicates.Predicate_Array
      is
      begin
         if Index > Predicates'Last then
            return [];
         end if;

         declare
            P : constant Leander.Core.Predicates.Instance :=
                  Leander.Core.Predicates.Predicate
                    (Predicates (Index).Class_Id,
                     Leander.Core.Types.Reference
                       (Predicates (Index).Get_Type.Apply
                          (Context.Current_Substitution)));
            Head : Leander.Core.Predicates.Predicate_Array (1 .. 1) := [P];
         begin
            if Context.Class_Environment = null then
               return Head & Reduce (Index + 1);
            end if;

            begin
               return Context.Class_Environment.To_Head_Normal_Form (P)
                 & Reduce (Index + 1);
            exception
               when Constraint_Error =>
                  Head (1) := P;
                  return Head & Reduce (Index + 1);
            end;
         end;
      end Reduce;

   begin
      if Predicates'Length > 0 then
         Default_Reduced (Context, Reduce (Predicates'First), Keep);
      end if;
   end Default_Ambiguous;

   ---------------------
   -- Default_Reduced --
   ---------------------

   procedure Default_Reduced
     (Context    : in out Inference_Context'Class;
      Predicates : Leander.Core.Predicates.Predicate_Array;
      Keep       : Leander.Core.Tyvars.Tyvar_Array)
   is
      Done : Leander.Core.Tyvars.Tyvar_Array (1 .. Predicates'Length);
      Last : Natural := 0;

      function Type_Of
        (P : Leander.Core.Predicates.Instance)
         return Leander.Core.Types.Reference
      is (Leander.Core.Types.Reference
            (P.Get_Type.Apply (Context.Current_Substitution)));

      function Instance_Exists
        (Class : Conid;
         T     : Leander.Core.Types.Reference)
         return Boolean;
      --  Whether Class T holds.  Without the classes to ask -- in a
      --  class's or an instance's own context -- assume it does for the
      --  classes Int is known to have instances of.

      ---------------------
      -- Instance_Exists --
      ---------------------

      function Instance_Exists
        (Class : Conid;
         T     : Leander.Core.Types.Reference)
         return Boolean
      is
      begin
         if Context.Class_Environment = null then
            return Class /= To_Conid ("Fractional")
              and then Class /= To_Conid ("Floating")
              and then Class /= To_Conid ("RealFrac")
              and then Class /= To_Conid ("RealFloat");
         end if;
         return Context.Class_Environment.Entails
           ([], Leander.Core.Predicates.Predicate (Class, T));
      end Instance_Exists;

   begin
      for P of Predicates loop
         declare
            T : constant Leander.Core.Types.Reference := Type_Of (P);
         begin
            if T.Is_Variable
              and then Leander.Core.Tyvars.Intersection
                ([T.Variable], Keep)'Length = 0
              and then Leander.Core.Tyvars.Intersection
                ([T.Variable], Done (1 .. Last))'Length = 0
            then
               Last := Last + 1;
               Done (Last) := T.Variable;

               declare
                  V        : constant Leander.Core.Tyvars.Instance :=
                               T.Variable;
                  Simple   : Boolean := True;
                  Numeric  : Boolean := False;
                  Standard : Boolean := True;
               begin
                  --  Every predicate that mentions V.
                  for Q of Predicates loop
                     declare
                        QT : constant Leander.Core.Types.Reference :=
                               Type_Of (Q);
                     begin
                        if Leander.Core.Tyvars.Intersection
                          ([V], QT.Get_Tyvars)'Length > 0
                        then
                           if not QT.Is_Variable then
                              Simple := False;
                           end if;
                           Numeric := Numeric or else Is_Numeric (Q.Class_Name);
                           Standard :=
                             Standard and then Is_Standard (Q.Class_Name);
                        end if;
                     end;
                  end loop;

                  if Simple and then Numeric and then Standard then
                     for D of Defaults loop
                        if (for all Q of Predicates =>
                              Leander.Core.Tyvars.Intersection
                                ([V], Type_Of (Q).Get_Tyvars)'Length = 0
                              or else Instance_Exists (Q.Class_Id, D))
                        then
                           Leander.Core.Types.Unification.Unify
                             (Context, Leander.Core.Types.TVar (V), D);
                           exit;
                        end if;
                     end loop;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Default_Reduced;

   ---------------------
   -- Check_Instances --
   ---------------------

   procedure Check_Instances
     (Context    : in out Inference_Context'Class;
      Predicates : Leander.Core.Predicates.Predicate_Array;
      Keep       : Leander.Core.Tyvars.Tyvar_Array;
      Binding    : Leander.Core.Bindings.Reference := null)
   is
      use type Leander.Core.Bindings.Reference;

      procedure Report
        (Constraint : String;
         Problem    : String := "no instance for ");

      ------------
      -- Report --
      ------------

      procedure Report
        (Constraint : String;
         Problem    : String := "no instance for ")
      is

         function Bracketed (S : String) return String;
         --  "Show a -> b" as "Show (a -> b)": a compound type in
         --  parentheses, unless they already enclose all of it.  Only for
         --  the message; Predicate.Show also names dictionaries.

         ---------------
         -- Bracketed --
         ---------------

         function Bracketed (S : String) return String is
            Space : constant Natural :=
                      Ada.Strings.Fixed.Index (S, " ");
         begin
            if Space = 0 then
               return S;
            end if;

            declare
               T     : constant String := S (Space + 1 .. S'Last);
               Depth : Integer := 0;
               Whole : Boolean := T'Length > 0
                                    and then T (T'First) in '(' | '[';
            begin
               if Ada.Strings.Fixed.Index (T, " ") = 0 then
                  return S;
               end if;

               --  Already enclosed if the bracket opened first closes
               --  only at the very end.
               for I in T'Range loop
                  if T (I) in '(' | '[' then
                     Depth := Depth + 1;
                  elsif T (I) in ')' | ']' then
                     Depth := Depth - 1;
                     if Depth = 0 and then I < T'Last then
                        Whole := False;
                     end if;
                  end if;
               end loop;

               if Whole then
                  return S;
               else
                  return S (S'First .. Space) & "(" & T & ")";
               end if;
            end;
         end Bracketed;

         Constraint_Image : constant String := Bracketed (Constraint);

      begin
         if Binding = null then
            --  An expression on its own, as Compile has: fail the context,
            --  which Compile reports, rather than noting an error against
            --  the module state that a later load would see.
            Context.Error (Problem & Constraint_Image);
            return;
         else
            declare
               Alts : constant Leander.Core.Alts.Reference_Array :=
                        Binding.Alts;
            begin
               --  The binding an expression signature makes has a name
               --  the source never wrote (#196).
               Alts (Alts'First).Expression.Error
                 (Problem & Constraint_Image
                  & (if Leander.Names.Is_Generated (To_String (Binding.Name))
                     then ""
                     else ", needed by " & To_String (Binding.Name)));
            end;
         end if;
         Context.Reject;
      end Report;

      function Unsatisfiable
        (Q : Leander.Core.Predicates.Instance)
         return String;
      --  Empty when Q can be reduced to head-normal form; otherwise the
      --  constraint inside it that has no instance.  Type variables may be
      --  left, but if a type's head is a constructor no instance matches,
      --  nothing can ever satisfy it: Show (a -> b), from show map, or
      --  Ord [t] with no Ord [a] (#76, #158).

      -------------------
      -- Unsatisfiable --
      -------------------

      function Unsatisfiable
        (Q : Leander.Core.Predicates.Instance)
         return String
      is
         Prefix : constant String := "No instance found for ";
      begin
         declare
            Reduced : constant Leander.Core.Predicates.Predicate_Array :=
                        Context.Class_Environment.To_Head_Normal_Form (Q)
              with Unreferenced;
         begin
            return "";
         end;
      exception
         when E : Constraint_Error =>
            declare
               Message : constant String :=
                           Ada.Exceptions.Exception_Message (E);
            begin
               if Message'Length > Prefix'Length
                 and then Message (Message'First
                                   .. Message'First + Prefix'Length - 1)
                            = Prefix
               then
                  return Message (Message'First + Prefix'Length
                                  .. Message'Last);
               else
                  return Q.Show;
               end if;
            end;
      end Unsatisfiable;

   begin
      if Context.Class_Environment = null then
         return;
      end if;

      for P of Predicates loop
         declare
            Q : constant Leander.Core.Predicates.Instance :=
                  Leander.Core.Predicates.Predicate
                    (P.Class_Id,
                     Leander.Core.Types.Reference
                       (P.Get_Type.Apply (Context.Current_Substitution)));
         begin
            if Q.Get_Type.Get_Tyvars'Length = 0 then
               if not Context.Class_Environment.Entails ([], Q) then
                  Report (Q.Show);
                  return;
               end if;
            else
               declare
                  Missing : constant String := Unsatisfiable (Q);
               begin
                  if Missing /= "" then
                     Report (Missing);
                     return;
                  end if;
               end;
            end if;
         end;
      end loop;

      --  Every predicate can be satisfied, so each reduces to
      --  head-normal form.  A type variable still left in one, outside
      --  Keep, is one defaulting could not resolve, and nothing else ever
      --  will: the program is ambiguous (Haskell 2010, section 4.3.4;
      --  #158).  Its dictionary would otherwise be missing at link time.
      for P of Predicates loop
         declare
            use type Leander.Core.Tyvars.Tyvar_Array;
            Q : constant Leander.Core.Predicates.Instance :=
                  Leander.Core.Predicates.Predicate
                    (P.Class_Id,
                     Leander.Core.Types.Reference
                       (P.Get_Type.Apply (Context.Current_Substitution)));
         begin
            for R of Context.Class_Environment.To_Head_Normal_Form (Q) loop
               declare
                  Ambiguous : constant Leander.Core.Tyvars.Tyvar_Array :=
                                R.Get_Type.Get_Tyvars / Keep;
               begin
                  if Ambiguous'Length > 0 then
                     Report
                       (R.Show,
                        Problem =>
                          "ambiguous type variable "
                        & Ambiguous (Ambiguous'First).Show & " in ");
                     return;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Check_Instances;

end Leander.Core.Inference.Defaulting;
