with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with Leander.Core.Type_Synonyms;
with Leander.Core.Types;
with Leander.Environment;
with Leander.Handles;
with Leander.Host_Types;
with Leander.Names;

package body Leander.Bindings is

   use Ada.Strings.Unbounded;
   use Leander.Host_Types;

   subtype Type_Ref is Leander.Core.Types.Reference;

   type Type_Access is access constant Leander.Core.Types.Instance'Class;
   --  A type kept in a container, which needs a default.

   type Use_Kind is
     (Int_Use, Double_Use, Bool_Use, Char_Use, Text_Use, Unit_Use, Named_Use);
   --  How a Haskell type is written in Ada: Integer, Long_Float, Boolean,
   --  Character, a string, no value, or one of the binding's own types.

   type Ada_Use is
      record
         Kind  : Use_Kind := Unit_Use;
         Index : Natural := 0;
         --  For Named_Use, the binding's type, in Generator.Named.
      end record;

   package Use_Vectors is new Ada.Containers.Vectors (Positive, Ada_Use);

   type Named_Kind is (Record_Type, Array_Type);

   type Named_Type is
      record
         Name       : Unbounded_String;
         Kind       : Named_Kind := Record_Type;
         Haskell    : Type_Access;
         Fields     : Use_Vectors.Vector;
         Element    : Ada_Use;
         To_Value   : Boolean := False;
         --  Whether the body converts the type to a value: it is in an
         --  argument.
         From_Value : Boolean := False;
         --  Whether the body converts a value to the type: it is in a
         --  result.
      end record;

   package Named_Vectors is
     new Ada.Containers.Vectors (Positive, Named_Type);

   type Kind_Type is
      record
         Name      : Unbounded_String;
         Export    : Unbounded_String;
         --  The export the kind is named after, or "" for a synonym's.
         Signature : Type_Access;
         Arguments : Use_Vectors.Vector;
         Result    : Ada_Use;
      end record;

   package Kind_Vectors is new Ada.Containers.Vectors (Positive, Kind_Type);

   type Helper is
      record
         Name       : Unbounded_String;
         Definition : Type_Access;
      end record;

   package Helper_Vectors is new Ada.Containers.Vectors (Positive, Helper);

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   package String_Sorting is new String_Vectors.Generic_Sorting;

   type Generator is
      record
         Module    : Unbounded_String;
         Package_Name : Unbounded_String;
         Helpers   : Helper_Vectors.Vector;
         Named     : Named_Vectors.Vector;
         Kinds     : Kind_Vectors.Vector;
         Declared  : Name_Sets.Set;
         --  Every name the package declares, in lower case.
         Unbounded : Boolean := False;
         --  Whether the package uses Ada.Strings.Unbounded.
         Floating : Boolean := False;
         --  Whether the package passes Doubles.
      end record;

   type Body_Text is
      record
         Name : Unbounded_String;
         Text : Unbounded_String;
      end record;
   --  A subprogram body, and the name it is ordered by.

   package Body_Vectors is new Ada.Containers.Vectors (Positive, Body_Text);

   NL : constant String := [1 => Character'Val (10)];

   Max_Line : constant := 79;

   Unchecked_Floats : constant String :=
                        "   pragma Validity_Checks (Off);" & NL
                        & "   --  A Double may be an infinity or a NaN,"
                        & " which is invalid data to" & NL
                        & "   --  GNAT's -gnatVf." & NL & NL;

   procedure Error (Message : String)
     with No_Return;

   function Img (N : Natural) return String;
   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Is_Ada_Identifier (Name : String) return Boolean;
   function Is_Package_Name (Name : String) return Boolean;
   function Kind_Name (Export : String) return String;
   --  The kind of the export Export: its name, with each letter that
   --  starts a word in upper case.

   procedure Declare_Name
     (G       : in out Generator;
      Name    : String;
      Context : String);
   --  Record that the package declares Name, for Context.

   function Helper_Name
     (G : Generator;
      T : Type_Ref)
      return String;
   --  The helper synonym whose type is T, or "".

   function Register
     (G       : in out Generator;
      Name    : String;
      Kind    : Named_Kind;
      T       : Type_Ref;
      Fields  : Use_Vectors.Vector;
      Element : Ada_Use;
      Context : String)
      return Ada_Use;
   --  The binding's type for T: one already made for T, or a new one.

   function Resolve
     (G       : in out Generator;
      T       : Type_Ref;
      Name    : String;
      Context : String)
      return Ada_Use;
   --  How T is written in Ada, making the binding's own types it needs.
   --  Name is what a tuple of no helper's type is called. Context names
   --  the kind, for a message.

   procedure Mark_To_Value (G : in out Generator; Item : Ada_Use);
   procedure Mark_From_Value (G : in out Generator; Item : Ada_Use);

   procedure Add_Kind
     (G      : in out Generator;
      Name   : String;
      Export : String;
      T      : Type_Ref);

   function Ada_Name
     (G   : Generator;
      Use_Of : Ada_Use;
      Top : Boolean)
      return String;
   --  The Ada type for Use_Of: as an argument or a result when Top, and
   --  as a field or an element otherwise.

   function Wrap_Comment
     (Indent : String;
      Text   : String)
      return String;
   --  Text as comment lines starting with Indent, each one inside
   --  Max_Line.

   function String_Literal
     (Indent : String;
      Text   : String)
      return String;
   --  An expression for the string Text, starting with Indent, split into
   --  concatenated literals to keep inside Max_Line.

   function Header (G : Generator) return String;

   function Spec_Text (G : Generator) return String;
   function Body_Text_Of (G : Generator) return String;

   --------------
   -- Add_Kind --
   --------------

   procedure Add_Kind
     (G      : in out Generator;
      Name   : String;
      Export : String;
      T      : Type_Ref)
   is
      Kind   : Kind_Type;
      Cursor : Type_Ref := T;
      Count  : Natural := 0;
   begin
      if not Is_Ada_Identifier (Name) then
         Error (Name & " is not an Ada identifier, so it can't name a kind");
      end if;

      if Has_Variable (T) or else not Is_Export_Type (T) then
         Error (Name & ": " & T.Show & " is not a type a host can exchange");
      end if;

      Declare_Name (G, Name, Name);
      Declare_Name (G, "Find_" & Name, Name);
      Declare_Name (G, Name & "_Names", Name);
      Declare_Name (G, Name & "_Type", Name);

      Kind.Name := To_Unbounded_String (Name);
      Kind.Export := To_Unbounded_String (Export);
      Kind.Signature := Type_Access (T);

      while Is_Function (Cursor) loop
         Count := Count + 1;
         declare
            Argument : constant Ada_Use :=
                         Resolve (G, Cursor.Left.Right,
                                  Name & "_Argument_" & Img (Count), Name);
         begin
            if Argument.Kind = Unit_Use then
               Error (Name & ": an argument of type (), which --ada-binding"
                      & " can't write; use Leander.Calls");
            end if;
            Mark_To_Value (G, Argument);
            Kind.Arguments.Append (Argument);
         end;
         Cursor := Cursor.Right;
      end loop;

      if Is_Action (Cursor) then
         Cursor := Cursor.Right;
      end if;

      Kind.Result := Resolve (G, Cursor, Name & "_Result", Name);
      Mark_From_Value (G, Kind.Result);
      G.Kinds.Append (Kind);
   end Add_Kind;

   --------------
   -- Ada_Name --
   --------------

   function Ada_Name
     (G   : Generator;
      Use_Of : Ada_Use;
      Top : Boolean)
      return String
   is
   begin
      case Use_Of.Kind is
         when Int_Use =>
            return "Integer";
         when Double_Use =>
            return "Long_Float";
         when Bool_Use =>
            return "Boolean";
         when Char_Use =>
            return "Character";
         when Text_Use =>
            return (if Top then "String"
                    else "Ada.Strings.Unbounded.Unbounded_String");
         when Unit_Use =>
            raise Program_Error with "() has no Ada type";
         when Named_Use =>
            return To_String (G.Named (Use_Of.Index).Name);
      end case;
   end Ada_Name;

   ------------------
   -- Body_Text_Of --
   ------------------

   function Body_Text_Of (G : Generator) return String is
      Result : Unbounded_String;
      Bodies : Body_Vectors.Vector;

      procedure Add (Name : String; Text : String);
      --  A body of the subprogram Name, with its comment box.

      function Element_From_Value
        (Use_Of : Ada_Use;
         Source : String)
         return String;
      --  An expression converting the value Source to Use_Of, as an
      --  element or a field.

      function Element_To_Value
        (Use_Of : Ada_Use;
         Source : String)
         return String;
      --  An expression converting Source, of Use_Of as an element or a
      --  field, to a value.

      procedure Add_Kind_Bodies (Kind : Kind_Type);
      procedure Add_Named_Bodies (Named : Named_Type);

      ---------
      -- Add --
      ---------

      procedure Add (Name : String; Text : String) is
         Rule : constant String := [1 .. Name'Length + 6 => '-'];
      begin
         Bodies.Append
           (Body_Text'
              (Name => To_Unbounded_String (Lower (Name)),
               Text => To_Unbounded_String
                 ("   " & Rule & NL
                  & "   -- " & Name & " --" & NL
                  & "   " & Rule & NL
                  & NL
                  & Text)));
      end Add;

      ---------------------
      -- Add_Kind_Bodies --
      ---------------------

      procedure Add_Kind_Bodies (Kind : Kind_Type) is
         Name      : constant String := To_String (Kind.Name);
         Type_Name : constant String := Name & "_Type";
         Count     : constant Natural := Natural (Kind.Arguments.Length);
         Pad       : constant Natural := 6;
         Is_Procedure : constant Boolean := Kind.Result.Kind = Unit_Use;

         function Padded (S : String) return String
         is (S & [1 .. Pad - S'Length => ' ']);

         Parameters : Unbounded_String;
         Call_Text  : Unbounded_String;
      begin
         Add ("Find_" & Name,
              "   function Find_" & Name & NL
              & "     (Handle : Leander.Handle'Class;" & NL
              & "      Name   : String"
              & (if Kind.Export = "" then ""
                 else " := """ & To_String (Kind.Export) & """")
              & ")" & NL
              & "      return " & Name & NL
              & "   is" & NL
              & "   begin" & NL
              & "      return Result : " & Name & " do" & NL
              & "         Result.Export :=" & NL
              & "           Leander.Calls.Find (Handle, Name, "
              & Type_Name & ");" & NL
              & "      end return;" & NL
              & "   end Find_" & Name & ";" & NL);

         Add (Name & "_Names",
              "   function " & Name & "_Names" & NL
              & "     (Handle : Leander.Handle'Class)" & NL
              & "      return Name_Array" & NL
              & "   is" & NL
              & "   begin" & NL
              & "      return Leander.Calls.Export_Names" & NL
              & "        (Handle, " & Type_Name & ");" & NL
              & "   end " & Name & "_Names;" & NL);

         Parameters := To_Unbounded_String
           ("     (Handle : Leander.Handle'Class;" & NL
            & "      Item   : " & Name);
         for I in 1 .. Count loop
            Append (Parameters,
                    ";" & NL & "      " & Padded ("A" & Img (I)) & " : "
                    & Ada_Name (G, Kind.Arguments (I), True));
         end loop;
         Append (Parameters, ")");

         if Count = 0 then
            Call_Text := To_Unbounded_String
              ("        Leander.Calls.Call (Handle, Item.Export);" & NL);
         else
            Call_Text := To_Unbounded_String
              ("        Leander.Calls.Call" & NL
               & "          (Handle, Item.Export," & NL);
            for I in 1 .. Count loop
               declare
                  Argument : constant Ada_Use := Kind.Arguments (I);
                  Prefix   : constant String :=
                               (if I = 1 then "           ["
                                else "            ");
                  Suffix   : constant String :=
                               (if I = Count then "]);" else ",");
                  Convert  : constant String :=
                               (if Argument.Kind = Named_Use
                                then "To_Value" else "LV.To_Value");
               begin
                  Append (Call_Text,
                          Prefix & Convert & " (A" & Img (I) & ")"
                          & Suffix & NL);
               end;
            end loop;
         end if;

         if Is_Procedure then
            Add ("Call",
                 "   procedure Call" & NL
                 & To_String (Parameters) & NL
                 & "   is" & NL
                 & "      Result : constant LV.Value :=" & NL
                 & To_String (Call_Text)
                 & "      pragma Unreferenced (Result);" & NL
                 & "   begin" & NL
                 & "      null;" & NL
                 & "   end Call;" & NL);
         else
            declare
               Read : constant String :=
                        (case Kind.Result.Kind is
                            when Int_Use => "LV.To_Integer (Result)",
                            when Double_Use => "LV.To_Double (Result)",
                            when Bool_Use => "LV.To_Boolean (Result)",
                            when Char_Use => "LV.To_Character (Result)",
                            when Text_Use => "LV.To_String (Result)",
                            when Named_Use =>
                              "To_" & Ada_Name (G, Kind.Result, True)
                              & " (Result)",
                            when Unit_Use => "");
            begin
               Add ("Call",
                    "   function Call" & NL
                    & To_String (Parameters) & NL
                    & "      return " & Ada_Name (G, Kind.Result, True) & NL
                    & "   is" & NL
                    & "      Result : constant LV.Value :=" & NL
                    & To_String (Call_Text)
                    & "   begin" & NL
                    & "      return " & Read & ";" & NL
                    & "   end Call;" & NL);
            end;
         end if;
      end Add_Kind_Bodies;

      ----------------------
      -- Add_Named_Bodies --
      ----------------------

      procedure Add_Named_Bodies (Named : Named_Type) is
         Name : constant String := To_String (Named.Name);
      begin
         if Named.From_Value then
            if Named.Kind = Record_Type then
               declare
                  Text : Unbounded_String :=
                           To_Unbounded_String
                             ("   function To_" & Name & NL
                              & "     (Item : LV.Value)" & NL
                              & "      return " & Name & NL
                              & "   is" & NL
                              & "   begin" & NL
                              & "      return" & NL);
                  Count : constant Natural := Natural (Named.Fields.Length);
               begin
                  for I in 1 .. Count loop
                     Append
                       (Text,
                        (if I = 1 then "        (" else "         ")
                        & "F" & Img (I) & " =>" & NL
                        & "            "
                        & Element_From_Value
                            (Named.Fields (I),
                             "LV.Element (Item, " & Img (I) & ")")
                        & (if I = Count then ");" else ",") & NL);
                  end loop;
                  Append (Text, "   end To_" & Name & ";" & NL);
                  Add ("To_" & Name, To_String (Text));
               end;
            else
               Add ("To_" & Name,
                    "   function To_" & Name & NL
                    & "     (Item : LV.Value)" & NL
                    & "      return " & Name & NL
                    & "   is" & NL
                    & "   begin" & NL
                    & "      return Result : " & Name
                    & " (1 .. LV.Length (Item)) do" & NL
                    & "         for I in Result'Range loop" & NL
                    & "            Result (I) :=" & NL
                    & "              "
                    & Element_From_Value
                        (Named.Element, "LV.Element (Item, I)") & ";" & NL
                    & "         end loop;" & NL
                    & "      end return;" & NL
                    & "   end To_" & Name & ";" & NL);
            end if;
         end if;

         if Named.To_Value then
            if Named.Kind = Record_Type then
               declare
                  Text : Unbounded_String :=
                           To_Unbounded_String
                             ("   function To_Value" & NL
                              & "     (Item : " & Name & ")" & NL
                              & "      return LV.Value" & NL
                              & "   is" & NL
                              & "   begin" & NL
                              & "      return LV.Tuple" & NL);
                  Count : constant Natural := Natural (Named.Fields.Length);
               begin
                  for I in 1 .. Count loop
                     Append
                       (Text,
                        (if I = 1 then "        ([" else "          ")
                        & Element_To_Value
                            (Named.Fields (I), "Item.F" & Img (I))
                        & (if I = Count then "]);" else ",") & NL);
                  end loop;
                  Append (Text, "   end To_Value;" & NL);
                  Add ("To_Value", To_String (Text));
               end;
            else
               Add ("To_Value",
                    "   function To_Value" & NL
                    & "     (Item : " & Name & ")" & NL
                    & "      return LV.Value" & NL
                    & "   is" & NL
                    & "      Items : LV.Value_Array (1 .. Item'Length);" & NL
                    & "   begin" & NL
                    & "      for I in Item'Range loop" & NL
                    & "         Items (I - Item'First + 1) :=" & NL
                    & "           "
                    & Element_To_Value (Named.Element, "Item (I)") & ";"
                    & NL
                    & "      end loop;" & NL
                    & "      return LV.List (Items);" & NL
                    & "   end To_Value;" & NL);
            end if;
         end if;
      end Add_Named_Bodies;

      ------------------------
      -- Element_From_Value --
      ------------------------

      function Element_From_Value
        (Use_Of : Ada_Use;
         Source : String)
         return String
      is
      begin
         case Use_Of.Kind is
            when Int_Use =>
               return "LV.To_Integer (" & Source & ")";
            when Double_Use =>
               return "LV.To_Double (" & Source & ")";
            when Bool_Use =>
               return "LV.To_Boolean (" & Source & ")";
            when Char_Use =>
               return "LV.To_Character (" & Source & ")";
            when Text_Use =>
               return "SU.To_Unbounded_String" & NL
                 & "                (LV.To_String (" & Source & "))";
            when Named_Use =>
               return "To_" & Ada_Name (G, Use_Of, False)
                 & " (" & Source & ")";
            when Unit_Use =>
               raise Program_Error with "() has no Ada type";
         end case;
      end Element_From_Value;

      ----------------------
      -- Element_To_Value --
      ----------------------

      function Element_To_Value
        (Use_Of : Ada_Use;
         Source : String)
         return String
      is
      begin
         case Use_Of.Kind is
            when Int_Use | Double_Use | Bool_Use | Char_Use =>
               return "LV.To_Value (" & Source & ")";
            when Text_Use =>
               return "LV.To_Value (SU.To_String (" & Source & "))";
            when Named_Use =>
               return "To_Value (" & Source & ")";
            when Unit_Use =>
               raise Program_Error with "() has no Ada type";
         end case;
      end Element_To_Value;

   begin
      Append (Result, Header (G));
      Append (Result, "with Leander.Values;" & NL & NL);
      Append (Result,
              "package body " & To_String (G.Package_Name) & " is" & NL & NL);
      if G.Floating then
         Append (Result, Unchecked_Floats);
      end if;
      Append (Result, "   package LV renames Leander.Values;" & NL);
      if G.Unbounded then
         Append (Result, "   package SU renames Ada.Strings.Unbounded;" & NL);
      end if;
      Append (Result, NL);

      for Kind of G.Kinds loop
         Append (Result,
                 "   " & To_String (Kind.Name) & "_Type : constant String :="
                 & NL
                 & String_Literal ("     ", Kind.Signature.Show) & ";"
                 & NL & NL);
      end loop;

      declare
         Any : Boolean := False;
      begin
         for Named of G.Named loop
            declare
               Name : constant String := To_String (Named.Name);
            begin
               if Named.From_Value then
                  Append (Result,
                          "   function To_" & Name & NL
                          & "     (Item : LV.Value)" & NL
                          & "      return " & Name & ";" & NL);
                  Any := True;
               end if;
               if Named.To_Value then
                  Append (Result,
                          "   function To_Value" & NL
                          & "     (Item : " & Name & ")" & NL
                          & "      return LV.Value;" & NL);
                  Any := True;
               end if;
            end;
         end loop;
         if Any then
            Append (Result, NL);
         end if;
      end;

      for Named of G.Named loop
         Add_Named_Bodies (Named);
      end loop;
      for Kind of G.Kinds loop
         Add_Kind_Bodies (Kind);
      end loop;

      --  The bodies in alphabetical order, as GNAT's style check -gnatyo
      --  wants them. Insertion keeps overloads in the order they came.

      declare
         Ordered : Body_Vectors.Vector;
      begin
         for Item of Bodies loop
            declare
               Position : Natural := Natural (Ordered.Length) + 1;
            begin
               for I in 1 .. Natural (Ordered.Length) loop
                  if Item.Name < Ordered (I).Name then
                     Position := I;
                     exit;
                  end if;
               end loop;
               Ordered.Insert (Position, Item);
            end;
         end loop;

         for I in 1 .. Natural (Ordered.Length) loop
            if I > 1 then
               Append (Result, NL);
            end if;
            Append (Result, Ordered (I).Text);
         end loop;
      end;

      Append (Result,
              NL & "end " & To_String (G.Package_Name) & ";" & NL);
      return To_String (Result);
   end Body_Text_Of;

   ------------------
   -- Declare_Name --
   ------------------

   procedure Declare_Name
     (G       : in out Generator;
      Name    : String;
      Context : String)
   is
   begin
      if G.Declared.Contains (Lower (Name)) then
         Error (Context & ": the binding would declare " & Name
                & " twice; rename one of the module's types");
      end if;
      G.Declared.Insert (Lower (Name));
   end Declare_Name;

   --------------------------
   -- Default_Package_Name --
   --------------------------

   function Default_Package_Name (Module_Name : String) return String is
      Result : String := Module_Name;
   begin
      for Ch of Result loop
         if Ch = '.' then
            Ch := '_';
         end if;
      end loop;
      return Result & "_Binding";
   end Default_Package_Name;

   -----------
   -- Error --
   -----------

   procedure Error (Message : String) is
   begin
      raise Binding_Error with Message;
   end Error;

   ---------------
   -- File_Name --
   ---------------

   function File_Name
     (Package_Name : String;
      Extension    : String)
      return String
   is
      Result : String := Lower (Package_Name);
   begin
      for Ch of Result loop
         if Ch = '.' then
            Ch := '-';
         end if;
      end loop;
      return Result & "." & Extension;
   end File_Name;

   --------------
   -- Generate --
   --------------

   function Generate
     (Handle       : Leander.Handle'Class;
      Package_Name : String := "")
      return Binding_Text
   is
      Env    : constant Leander.Environment.Reference :=
                 Handle.H.Environment;
      Module : constant String := Env.Name;
      Name   : constant String :=
                 (if Package_Name = "" then Default_Package_Name (Module)
                  else Package_Name);
      G      : Generator;

      Kind_Synonyms : String_Vectors.Vector;
      Synonyms      : String_Vectors.Vector;
      Exports       : String_Vectors.Vector;
   begin
      if not Is_Package_Name (Name) then
         Error (Name & " is not an Ada package name");
      end if;

      G.Module := To_Unbounded_String (Module);
      G.Package_Name := To_Unbounded_String (Name);

      --  Names the package declares or uses itself, which a kind or a
      --  type of the module mustn't take.

      declare
         Words : constant String :=
                   "Call Name_Array LV SU Leander Ada To_Value Handle Item"
                   & " Items Result Export Name I ";
         Start : Positive := Words'First;
      begin
         for I in Words'Range loop
            if Words (I) = ' ' then
               G.Declared.Include (Lower (Words (Start .. I - 1)));
               Start := I + 1;
            end if;
         end loop;
      end;

      declare
         Start : Positive := Name'First;
      begin
         for I in Name'Range loop
            if Name (I) = '.' then
               G.Declared.Include (Lower (Name (Start .. I - 1)));
               Start := I + 1;
            end if;
         end loop;
         G.Declared.Include (Lower (Name (Start .. Name'Last)));
      end;

      for Synonym of Env.Own_Synonyms loop
         Synonyms.Append (Leander.Names.To_String (Synonym));
      end loop;
      String_Sorting.Sort (Synonyms);

      for Synonym of Synonyms loop
         declare
            Key : constant String := Env.Synonym_Key (Synonym);
            Id  : constant Leander.Core.Conid := Leander.Core.To_Conid (Key);
         begin
            if Key /= ""
              and then Leander.Core.Type_Synonyms.Exists (Id)
              and then Leander.Core.Type_Synonyms.Arity (Id) = 0
            then
               declare
                  Definition : constant Type_Ref :=
                                 Leander.Core.Type_Synonyms.Definition (Id);
               begin
                  if Is_Function (Definition)
                    or else Is_Action (Definition)
                  then
                     Kind_Synonyms.Append (Synonym);
                  else
                     G.Helpers.Append
                       (Helper'(To_Unbounded_String (Synonym),
                                Type_Access (Definition)));
                  end if;
               end;
            end if;
         end;
      end loop;

      for Synonym of Kind_Synonyms loop
         Add_Kind
           (G, Synonym, "",
            Leander.Core.Type_Synonyms.Definition
              (Leander.Core.To_Conid (Env.Synonym_Key (Synonym))));
      end loop;

      for Export of Env.Foreign_Export_Names loop
         declare
            Export_Name : constant String := Leander.Names.To_String (Export);
         begin
            if Env.Foreign_Export_Module (Export_Name) = Module then
               Exports.Append (Export_Name);
            end if;
         end;
      end loop;
      String_Sorting.Sort (Exports);

      for Export of Exports loop
         Add_Kind (G, Kind_Name (Export), Export,
                   Env.Foreign_Export_Type (Export));
      end loop;

      if G.Kinds.Is_Empty then
         Error ("the module " & Module & " declares no foreign export, and"
                & " no type synonym for a function or an action: it has"
                & " nothing to bind");
      end if;

      return (Package_Name   => To_Unbounded_String (Name),
              Spec           => To_Unbounded_String (Spec_Text (G)),
              Implementation => To_Unbounded_String (Body_Text_Of (G)));
   end Generate;

   ------------
   -- Header --
   ------------

   function Header (G : Generator) return String is
   begin
      return Wrap_Comment
        ("--  ",
         To_String (G.Package_Name) & ": generated by leander --ada-binding"
         & " from the module " & To_String (G.Module) & " (ADR 0004)."
         & " Do not edit it: generate it again when the module changes.")
        & NL;
   end Header;

   -----------------
   -- Helper_Name --
   -----------------

   function Helper_Name
     (G : Generator;
      T : Type_Ref)
      return String
   is
   begin
      for Item of G.Helpers loop
         if (Is_Tuple (Type_Ref (Item.Definition))
             or else Is_List (Type_Ref (Item.Definition)))
           and then Leander.Core.Types.Equivalent (Item.Definition, T)
         then
            return To_String (Item.Name);
         end if;
      end loop;
      return "";
   end Helper_Name;

   ---------
   -- Img --
   ---------

   function Img (N : Natural) return String is
      S : constant String := N'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   -----------------------
   -- Is_Ada_Identifier --
   -----------------------

   function Is_Ada_Identifier (Name : String) return Boolean is

      Reserved : constant String :=
                   " abort abs abstract accept access aliased all and array"
                   & " at begin body case constant declare delay delta"
                   & " digits do else elsif end entry exception exit for"
                   & " function generic goto if in interface is limited loop"
                   & " mod new not null of or others out overriding package"
                   & " parallel pragma private procedure protected raise"
                   & " range record rem renames requeue return reverse"
                   & " select separate some subtype synchronized tagged task"
                   & " terminate then type until use when while with xor ";

      function Is_Letter (Ch : Character) return Boolean
      is (Ch in 'A' .. 'Z' | 'a' .. 'z');

   begin
      return Name'Length > 0
        and then Is_Letter (Name (Name'First))
        and then (for all Ch of Name =>
                    Is_Letter (Ch) or else Ch in '0' .. '9' | '_')
        and then Name (Name'Last) /= '_'
        and then Ada.Strings.Fixed.Index (Name, "__") = 0
        and then Ada.Strings.Fixed.Index
          (Reserved, " " & Lower (Name) & " ") = 0;
   end Is_Ada_Identifier;

   ---------------------
   -- Is_Package_Name --
   ---------------------

   function Is_Package_Name (Name : String) return Boolean is
      Start : Positive := Name'First;
   begin
      for I in Name'Range loop
         if Name (I) = '.' then
            if not Is_Ada_Identifier (Name (Start .. I - 1)) then
               return False;
            end if;
            Start := I + 1;
         end if;
      end loop;
      return Start <= Name'Last
        and then Is_Ada_Identifier (Name (Start .. Name'Last));
   end Is_Package_Name;

   ---------------
   -- Kind_Name --
   ---------------

   function Kind_Name (Export : String) return String is
      Result : String := Export;
      Start  : Boolean := True;
   begin
      for Ch of Result loop
         if Start then
            Ch := Ada.Characters.Handling.To_Upper (Ch);
         end if;
         Start := Ch = '_';
      end loop;
      return Result;
   end Kind_Name;

   ---------------------
   -- Mark_From_Value --
   ---------------------

   procedure Mark_From_Value (G : in out Generator; Item : Ada_Use) is
   begin
      if Item.Kind = Named_Use then
         declare
            Named : Named_Type renames G.Named (Item.Index);
         begin
            Named.From_Value := True;
            if Named.Kind = Array_Type then
               Mark_From_Value (G, Named.Element);
            end if;
         end;
      end if;
   end Mark_From_Value;

   -------------------
   -- Mark_To_Value --
   -------------------

   procedure Mark_To_Value (G : in out Generator; Item : Ada_Use) is
   begin
      if Item.Kind = Named_Use then
         declare
            Named : Named_Type renames G.Named (Item.Index);
         begin
            Named.To_Value := True;
            if Named.Kind = Array_Type then
               Mark_To_Value (G, Named.Element);
            end if;
         end;
      end if;
   end Mark_To_Value;

   --------------
   -- Register --
   --------------

   function Register
     (G       : in out Generator;
      Name    : String;
      Kind    : Named_Kind;
      T       : Type_Ref;
      Fields  : Use_Vectors.Vector;
      Element : Ada_Use;
      Context : String)
      return Ada_Use
   is
   begin
      for I in 1 .. Natural (G.Named.Length) loop
         if G.Named (I).Kind = Kind
           and then Leander.Core.Types.Equivalent (G.Named (I).Haskell, T)
         then
            return (Named_Use, I);
         end if;
      end loop;

      if not Is_Ada_Identifier (Name) then
         Error (Context & ": " & Name & " is not an Ada identifier, so it"
                & " can't name the type " & T.Show);
      end if;

      Declare_Name (G, Name, Context);
      Declare_Name (G, "To_" & Name, Context);

      G.Named.Append
        (Named_Type'
           (Name       => To_Unbounded_String (Name),
            Kind       => Kind,
            Haskell    => Type_Access (T),
            Fields     => Fields,
            Element    => Element,
            To_Value   => False,
            From_Value => False));
      return (Named_Use, Natural (G.Named.Length));
   end Register;

   -------------
   -- Resolve --
   -------------

   function Resolve
     (G       : in out Generator;
      T       : Type_Ref;
      Name    : String;
      Context : String)
      return Ada_Use
   is

      function Is_Field (Field : Type_Ref) return Boolean
      is (Type_Name (Field) in "Int" | "Double" | "Bool" | "Char"
          or else (Is_List (Field) and then Type_Name (Field.Right) = "Char"));
      --  Whether a record can have a field of type Field.

      Cannot : constant String :=
                 ", which --ada-binding can't write; use Leander.Calls";

   begin
      if T.Is_Constructor then
         declare
            Image : constant String := Type_Name (T);
         begin
            if Image = "Int" then
               return (Int_Use, 0);
            elsif Image = "Double" then
               G.Floating := True;
               return (Double_Use, 0);
            elsif Image = "Bool" then
               return (Bool_Use, 0);
            elsif Image = "Char" then
               return (Char_Use, 0);
            elsif Image = "()" then
               return (Unit_Use, 0);
            end if;
         end;

      elsif Is_List (T) then
         if Type_Name (T.Right) = "Char" then
            return (Text_Use, 0);
         end if;

         declare
            Element : constant Ada_Use := Resolve (G, T.Right, Name, Context);
            Helper  : constant String := Helper_Name (G, T);
         begin
            if Element.Kind = Unit_Use then
               Error (Context & ": " & T.Show & " is a list of ()" & Cannot);
            elsif Element.Kind = Named_Use
              and then G.Named (Element.Index).Kind = Array_Type
            then
               Error (Context & ": " & T.Show & " is a list of lists"
                      & Cannot);
            end if;

            if Element.Kind = Text_Use then
               G.Unbounded := True;
            end if;

            declare
               --  Named before Register is called: it adds to G.Named,
               --  which a reference into it would stop.
               Array_Name : constant String :=
                              (if Helper /= "" then Helper
                               else (case Element.Kind is
                                        when Int_Use    => "Integer_Array",
                                        when Double_Use => "Long_Float_Array",
                                        when Bool_Use   => "Boolean_Array",
                                        when Char_Use   => "Character_Array",
                                        when Text_Use   => "String_Array",
                                        when Named_Use  =>
                                          To_String
                                            (G.Named (Element.Index).Name)
                                          & "_Array",
                                        when Unit_Use   => ""));
            begin
               return Register
                 (G, Array_Name, Array_Type, T, Use_Vectors.Empty_Vector,
                  Element, Context);
            end;
         end;

      elsif Is_Tuple (T) then
         declare
            Fields : Use_Vectors.Vector;
            Helper : constant String := Helper_Name (G, T);
         begin
            for Field of Tuple_Fields (T) loop
               if not Is_Field (Field) then
                  Error (Context & ": " & T.Show & " has a field of type "
                         & Field.Show & Cannot);
               end if;
               declare
                  Field_Use : constant Ada_Use :=
                                Resolve (G, Field, Name, Context);
               begin
                  if Field_Use.Kind = Text_Use then
                     G.Unbounded := True;
                  end if;
                  Fields.Append (Field_Use);
               end;
            end loop;

            return Register
              (G, (if Helper /= "" then Helper else Name),
               Record_Type, T, Fields, (Unit_Use, 0), Context);
         end;
      end if;

      Error (Context & ": " & T.Show & " is not a type a host can exchange");
   end Resolve;

   ---------------
   -- Spec_Text --
   ---------------

   function Spec_Text (G : Generator) return String is
      Result : Unbounded_String;
      Name   : constant String := To_String (G.Package_Name);
   begin
      Append (Result, Header (G));
      if G.Unbounded then
         Append (Result, "with Ada.Strings.Unbounded;" & NL);
      end if;
      Append (Result, "with Leander.Calls;" & NL & NL);
      Append (Result, "package " & Name & " is" & NL & NL);
      if G.Floating then
         Append (Result, Unchecked_Floats);
      end if;
      Append (Result,
              "   subtype Name_Array is Leander.Calls.Name_Array;" & NL);

      for Named of G.Named loop
         declare
            Type_Name : constant String := To_String (Named.Name);
         begin
            Append (Result, NL);
            if Named.Kind = Record_Type then
               Append (Result,
                       "   type " & Type_Name & " is" & NL
                       & "      record" & NL);
               declare
                  Count : constant Natural := Natural (Named.Fields.Length);
                  Width : constant Natural := 1 + Img (Count)'Length;
               begin
                  for I in 1 .. Count loop
                     declare
                        Field : constant String := "F" & Img (I);
                     begin
                        Append
                          (Result,
                           "         " & Field
                           & [1 .. Width - Field'Length => ' '] & " : "
                           & Ada_Name (G, Named.Fields (I), False) & ";"
                           & NL);
                     end;
                  end loop;
               end;
               Append (Result, "      end record;" & NL);
            else
               Append (Result,
                       "   type " & Type_Name & " is" & NL
                       & "     array (Positive range <>) of "
                       & Ada_Name (G, Named.Element, False) & ";" & NL);
            end if;
         end;
      end loop;

      for Kind of G.Kinds loop
         declare
            Kind_Name : constant String := To_String (Kind.Name);
            Export    : constant String := To_String (Kind.Export);
            Count     : constant Natural := Natural (Kind.Arguments.Length);
         begin
            Append (Result, NL);
            Append (Result,
                    Wrap_Comment
                      ("   --  ",
                       (if Export = ""
                        then Kind_Name & " :: "
                        else "foreign export """ & Export & """ :: ")
                       & Kind.Signature.Show));
            Append (Result,
                    "   type " & Kind_Name & " is private;" & NL & NL);

            Append (Result,
                    "   function Find_" & Kind_Name & NL
                    & "     (Handle : Leander.Handle'Class;" & NL
                    & "      Name   : String"
                    & (if Export = "" then ""
                       else " := """ & Export & """")
                    & ")" & NL
                    & "      return " & Kind_Name & ";" & NL
                    & "   --  The export Name of Handle's program, which must"
                    & " have this type." & NL
                    & "   --  Raises Leander.Calls.Export_Error if it has"
                    & " none." & NL & NL);

            Append (Result,
                    "   function " & Kind_Name & "_Names" & NL
                    & "     (Handle : Leander.Handle'Class)" & NL
                    & "      return Name_Array;" & NL
                    & "   --  The exports of Handle's program that have this"
                    & " type." & NL & NL);

            Append (Result,
                    (if Kind.Result.Kind = Unit_Use
                     then "   procedure Call" else "   function Call")
                    & NL
                    & "     (Handle : Leander.Handle'Class;" & NL
                    & "      Item   : " & Kind_Name);
            for I in 1 .. Count loop
               declare
                  Parameter : constant String := "A" & Img (I);
               begin
                  Append (Result,
                          ";" & NL & "      " & Parameter
                          & [1 .. 6 - Parameter'Length => ' '] & " : "
                          & Ada_Name (G, Kind.Arguments (I), True));
               end;
            end loop;
            Append (Result, ")");
            if Kind.Result.Kind /= Unit_Use then
               Append (Result,
                       NL & "      return "
                       & Ada_Name (G, Kind.Result, True));
            end if;
            Append (Result, ";" & NL);
         end;
      end loop;

      Append (Result, NL & "private" & NL);
      for Kind of G.Kinds loop
         Append (Result,
                 NL
                 & "   type " & To_String (Kind.Name) & " is" & NL
                 & "      record" & NL
                 & "         Export : Leander.Calls.Export;" & NL
                 & "      end record;" & NL);
      end loop;
      Append (Result, NL & "end " & Name & ";" & NL);
      return To_String (Result);
   end Spec_Text;

   --------------------
   -- String_Literal --
   --------------------

   function String_Literal
     (Indent : String;
      Text   : String)
      return String
   is
      Room   : constant Natural := Max_Line - Indent'Length - 6;
      Result : Unbounded_String;
      Start  : Positive := Text'First;
   begin
      if Text'Length <= Max_Line - Indent'Length - 3 then
         return Indent & """" & Text & """";
      end if;

      while Start <= Text'Last loop
         declare
            Last : Natural := Natural'Min (Text'Last, Start + Room - 1);
         begin
            if Last < Text'Last then
               --  End the piece after a space, if it has one.
               for I in reverse Start .. Last loop
                  if Text (I) = ' ' then
                     Last := I;
                     exit;
                  end if;
               end loop;
            end if;
            Append (Result,
                    (if Start = Text'First then Indent & """"
                     else NL & Indent & "& """)
                    & Text (Start .. Last) & """");
            Start := Last + 1;
         end;
      end loop;
      return To_String (Result);
   end String_Literal;

   ------------------
   -- Wrap_Comment --
   ------------------

   function Wrap_Comment
     (Indent : String;
      Text   : String)
      return String
   is
      Room   : constant Natural := Max_Line - Indent'Length;
      Result : Unbounded_String;
      Line   : Unbounded_String;
      Start  : Positive := Text'First;
   begin
      while Start <= Text'Last loop
         declare
            Space : constant Natural :=
                      Ada.Strings.Fixed.Index (Text (Start .. Text'Last), " ");
            Last  : constant Natural :=
                      (if Space = 0 then Text'Last else Space - 1);
            Word  : constant String := Text (Start .. Last);
         begin
            if Length (Line) > 0
              and then Length (Line) + 1 + Word'Length > Room
            then
               Append (Result, Indent & To_String (Line) & NL);
               Line := Null_Unbounded_String;
            end if;
            if Length (Line) > 0 then
               Append (Line, " ");
            end if;
            Append (Line, Word);
            Start := Last + 2;
         end;
      end loop;
      if Length (Line) > 0 then
         Append (Result, Indent & To_String (Line) & NL);
      end if;
      return To_String (Result);
   end Wrap_Comment;

   -----------
   -- Write --
   -----------

   procedure Write
     (Source_Path  : String;
      Package_Name : String;
      Directory    : String;
      Core_Size    : Natural)
   is
      Handle : Leander.Handle := Leander.Create (Core_Size);

      procedure Put_File (Path : String; Text : Unbounded_String);

      --------------
      -- Put_File --
      --------------

      procedure Put_File (Path : String; Text : Unbounded_String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
         Ada.Text_IO.Put (File, To_String (Text));
         Ada.Text_IO.Close (File);
         Ada.Text_IO.Put_Line ("Wrote " & Path);
      end Put_File;

   begin
      if Leander.Has_Errors (Handle.Load (Source_Path)) then
         Error (Source_Path & " does not compile");
      end if;

      declare
         Text : constant Binding_Text := Generate (Handle, Package_Name);
         Name : constant String := To_String (Text.Package_Name);

         function Path (Extension : String) return String
         is (if Directory = "" then File_Name (Name, Extension)
             else Ada.Directories.Compose
                    (Directory, File_Name (Name, Extension)));
      begin
         if Directory /= "" and then not Ada.Directories.Exists (Directory)
         then
            Ada.Directories.Create_Path (Directory);
         end if;
         Put_File (Path ("ads"), Text.Spec);
         Put_File (Path ("adb"), Text.Implementation);
      end;
      Handle.Close;
   exception
      when E : Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error =>
         Handle.Close;
         Error ("can't write the binding: "
                & Ada.Exceptions.Exception_Message (E));
      when others =>
         Handle.Close;
         raise;
   end Write;

end Leander.Bindings;
