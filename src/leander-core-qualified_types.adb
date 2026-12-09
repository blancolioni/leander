package body Leander.Core.Qualified_Types is

   --------------
   -- Allocate --
   --------------

   function Allocate
     (This : Instance)
      return Reference
   is
   begin
      return Reference (Core.Allocate (This));
   end Allocate;

   -----------
   -- Apply --
   -----------

   overriding function Apply
     (This  : not null access constant Instance;
      Subst : Leander.Core.Substitutions.Instance'Class)
      return access constant Instance
   is
      use type Leander.Core.Qualifiers.Reference;
      use type Leander.Core.Types.Reference;
      Qualifier : constant Leander.Core.Qualifiers.Reference :=
                    Leander.Core.Qualifiers.Reference
                      (This.Qualifier.all.Apply (Subst));
      QT        : constant Leander.Core.Types.Reference :=
                    Leander.Core.Types.Reference
                      (This.QT.all.Apply (Subst));
   begin
      --  Shared when the substitution leaves it alone (#231).
      if Qualifier = This.Qualifier and then QT = This.QT then
         return This;
      end if;

      return Qualified_Type (Qualifier, QT);
   end Apply;

   --------------
   -- Contains --
   --------------

   overriding function Contains
     (This  : Instance;
      Tyvar : Leander.Core.Tyvars.Instance'Class)
      return Boolean
   is
   begin
      return This.Qualifier.Contains (Tyvar)
        or else This.QT.Contains (Tyvar);
   end Contains;

   -----------------
   -- Instantiate --
   -----------------

   function Instantiate
     (This : not null access constant Instance'Class;
      Refs : Leander.Core.Types.Type_Array)
      return Reference
   is
      Result : constant Instance :=
                 Instance'
                   (Qualifier => This.Qualifier.all.Instantiate (Refs),
                    QT        => This.QT.all.Instantiate (Refs));
   begin
      return Allocate (Result);
   end Instantiate;

   --------------------
   -- Qualified_Type --
   --------------------

   function Qualified_Type
     (Qualifier : Leander.Core.Qualifiers.Reference;
      QT        : Leander.Core.Types.Reference)
      return Reference
   is
   begin
      return Allocate (Instance'(Qualifier, QT));
   end Qualified_Type;

   ----------
   -- Show --
   ----------

   overriding function Show (This : Instance) return String is
      Q : constant String := This.Qualifier.all.Show;
   begin
      return (if Q = "" then "" else Q & " => ") & This.QT.all.Show;
   end Show;

end Leander.Core.Qualified_Types;
