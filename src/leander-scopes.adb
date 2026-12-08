with Ada.Strings.Fixed;

with Leander.Core.Types;

package body Leander.Scopes is

   ----------------
   -- Add_Module --
   ----------------

   procedure Add_Module
     (This  : in out Instance;
      Alias : String;
      Env   : not null Leander.Environment.Reference)
   is
   begin
      if not This.Modules.Contains (Alias) then
         This.Modules.Insert (Alias, Env);
      end if;
   end Add_Module;

   ----------------
   -- Defer_Type --
   ----------------

   procedure Defer_Type
     (This     : in out Instance;
      Name     : String;
      Location : Leander.Source.Source_Location)
   is
   begin
      This.Deferred_Types.Append
        (Deferred_Type'(Length   => Name'Length,
                        Location => Location,
                        Name     => Name));
   end Defer_Type;

   ------------------
   -- Is_Qualified --
   ------------------

   function Is_Qualified (Written : String) return Boolean is
      Dot : constant Natural :=
              Ada.Strings.Fixed.Index (Written, ".");
   begin
      --  Only a leading component that looks like a module name makes this
      --  a qualified name; Scan_Qualified_Name has already applied the
      --  same rule when deciding to join the run at all.
      return Dot > Written'First
        and then Written (Written'First) in 'A' .. 'Z';
   end Is_Qualified;

   ----------------------------
   -- Iterate_Deferred_Types --
   ----------------------------

   procedure Iterate_Deferred_Types
     (This    : Instance;
      Process : not null access
        procedure (Name     : String;
                   Location : Leander.Source.Source_Location))
   is
   begin
      for Item of This.Deferred_Types loop
         Process (Item.Name, Item.Location);
      end loop;
   end Iterate_Deferred_Types;

   ------------------
   -- Module_Named --
   ------------------

   function Module_Named
     (This  : Instance;
      Alias : String)
      return Leander.Environment.Reference
   is (if This.Modules.Contains (Alias) then This.Modules (Alias) else null);

   ---------------
   -- New_Scope --
   ---------------

   function New_Scope (Self : String) return Reference is
   begin
      return Scope : constant Reference := new Instance do
         Scope.Self := To_Unbounded_String (Self);
      end return;
   end New_Scope;

   -------------
   -- Resolve --
   -------------

   procedure Resolve
     (This    : Instance;
      Written : String;
      Space   : Name_Space;
      Name    : out Ada.Strings.Unbounded.Unbounded_String;
      Message : out Ada.Strings.Unbounded.Unbounded_String)
   is
      Exported_Space : constant Leander.Environment.Export_Space :=
                         (case Space is
                             when Value_Space | Constructor_Space =>
                                Leander.Environment.Value_Names,
                             when Type_Space | Class_Space =>
                                Leander.Environment.Type_Names);
   begin
      Message := Null_Unbounded_String;

      if not Is_Qualified (Written) then
         --  An unqualified name is left exactly as written. It may be a
         --  top-level name this module declares, a lambda or where
         --  binding, or the left-hand side of a declaration -- and at the
         --  point of use they are indistinguishable. Which imported names
         --  can be reached bare is settled by Environment.Import instead,
         --  by what it does and does not insert under a bare key.
         Name := To_Unbounded_String (Written);
         return;
      end if;

      --  Longest qualifier first, so that "Data.Map.Map" prefers module
      --  "Data.Map" over module "Data".
      for Split in reverse Written'First + 1 .. Written'Last - 1 loop
         if Written (Split) = '.' then
            declare
               Qualifier : constant String :=
                             Written (Written'First .. Split - 1);
               Simple    : constant String :=
                             Written (Split + 1 .. Written'Last);
            begin
               if This.Modules.Contains (Qualifier)
                 and then
                   (Qualifier /= This.Self
                    or else This.Modules.Element (Qualifier).Is_Exported
                              (Simple, Exported_Space))
               then
                  --  An import's alias may be the module's own name too.
                  --  Then a name the import exports is the import's, and
                  --  any other is this module's own, below.
                  declare
                     Env : constant Leander.Environment.Reference :=
                             This.Modules (Qualifier);
                  begin
                     --  Is_Exported, not Declares: a name the module
                     --  keeps to itself is no more reachable behind a
                     --  qualifier than it is bare.
                     if Space = Type_Space
                       and then Env.Name = "Prelude"
                       and then Leander.Core.Types.Is_Primitive_Name
                                  (Simple)
                     then
                        --  Char, Int and the other types the machine
                        --  provides are the Prelude's in Haskell 2010,
                        --  but no module declares them, so none lists
                        --  them as exports. Behind the Prelude's
                        --  qualifier each is its own bare name, as it is
                        --  everywhere else (#224).
                        Name := To_Unbounded_String (Simple);
                     elsif Env.Is_Exported (Simple, Exported_Space) then
                        --  The key a re-export arrives under is its
                        --  declaring module's, not this one's (#168).
                        Name :=
                          To_Unbounded_String
                            (Env.Export_Key (Simple, Exported_Space));
                     else
                        Name := To_Unbounded_String (Written);
                        Message :=
                          To_Unbounded_String
                            ("module " & Qualifier & " does not export "
                             & Simple);
                     end if;
                  end;
                  return;
               elsif Qualifier = This.Self then
                  --  The module's own name, qualifying a name it declares
                  --  (section 5.5.1; #221). It means what the bare name
                  --  means, which is decided as it is for the bare name.
                  Name := To_Unbounded_String (Simple);
                  return;
               end if;
            end;
         end if;
      end loop;

      Name := To_Unbounded_String (Written);
      Message :=
        To_Unbounded_String
          ("no imported module is named "
           & Written (Written'First
                      .. Ada.Strings.Fixed.Index
                           (Written, ".", Ada.Strings.Backward) - 1));
   end Resolve;

end Leander.Scopes;
