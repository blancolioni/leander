with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Streams;
with Ada.Strings.Hash;
with Ada.Text_IO;
with Leander.Prelude_Names;
with Leander.Byte_Buffers;
with Leander.Source_Records;
with Leander.Calculus;

with Leander.Core.Expressions;
with Leander.Core.Expressions.Inference;
with Leander.Core.Inference;
with Leander.Core.Inference.Defaulting;
with Leander.Core.Predicates;
with Leander.Core.Qualified_Types;
with Leander.Core.Schemes;
with Leander.Core.Schemes.Serialize;
with Leander.Core.Type_Classes;
with Leander.Core.Type_Classes.Serialize;
with Leander.Core.Type_Synonyms;
with Leander.Core.Types.Serialize;
with Leander.Core.Type_Env;
with Leander.Core.Type_Instances;
with Leander.Core.Type_Instances.Serialize;
with Leander.Core.Types;
with Leander.Data_Types;
with Leander.Data_Types.Serialize;
with Leander.Environment.Prelude;
with Leander.Names;
with Leander.Primitives;
with Leander.Resources;
with Leander.Syntax.Expressions;

with Skit.Combinators;
with Skit.Compiler;
with Skit.Handles.Images;
with Skit.Terms;

package body Leander.Handles is

   --  Synthetic bookkeeping export names carrying module-level declarative
   --  metadata (classes, instance facts, data types, fixity) that has no
   --  export of its own to hang an Annotations-section payload off. Each is
   --  bound to a placeholder object (Skit.Combinators.I) purely so
   --  Skit.Handles.Images.Write's per-export lookup succeeds; the real
   --  payload travels as that export's annotation bytes. Namespaced per
   --  module (see issue #65) so two independently-dumped modules loaded
   --  together can't collide.

   Class_Prefix    : constant String := "class:";
   Data_Type_Prefix : constant String := "datatype:";
   Instance_Prefix : constant String := "instance:";
   Fixity_Prefix   : constant String := "fixity:";
   Synonym_Prefix  : constant String := "synonym:";
   Meta_Prefix     : constant String := "__leander_meta__:";

   Meta_Version : constant := 5;
   --  1: a bare version byte, meaning only "this image covers everything".
   --  2: that byte followed by the module's export state.
   --  3: as 2, with the export list split into its type names and its
   --     value names (#140). A version 2 list cannot say which a name
   --     was, so such an image falls back to the source.
   --  4: the version byte, then the source the image was compiled from
   --     (Source_Record), then the export state as in 3 (#183). An image is
   --     loaded only for exactly that source, so an image of any earlier
   --     version, which records none, falls back to the source.
   --
   --  The export state extends this payload rather than taking a prefix of
   --  its own on purpose. A reader that predates it ignores the bytes
   --  entirely, so a new version stays loadable; a new prefix would fall
   --  into On_Annotation's else branch of an older binary, be handed to
   --  Set_Scheme as though it were an encoded type, raise, get swallowed
   --  by Try_Load_Image's "when others", and silently demote a perfectly
   --  good image to a full source re-parse.

   function Has_Prefix (S, Prefix : String) return Boolean
   is (S'Length >= Prefix'Length
       and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function Source_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array;
   --  Source_Path's full name, size and modification time, as a version 4
   --  meta payload carries them after its version byte. An image is for a
   --  source only if its record is exactly this one, so it is compared as
   --  bytes and never decoded. The time is as Ada.Calendar.Split gives it,
   --  to the nanosecond: Ada.Calendar is all it needs, which matters on a
   --  host whose runtime has little more (Rose).

   function Img (N : Natural) return String;
   --  Natural'Image has a leading blank for the sign position; strip it so
   --  a class/data-type/instance's positional index embeds cleanly into a
   --  ':'-separated synthetic export name.

   ---------
   -- Img --
   ---------

   function Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Trailing_Index (S : String) return Positive;
   --  The Positive after S's last ':' -- the positional index a
   --  class/data-type/instance synthetic export name (see Img above) was
   --  built with, regardless of what Module_Name itself contains.

   --------------------
   -- Trailing_Index --
   --------------------

   function Trailing_Index (S : String) return Positive is
   begin
      for I in reverse S'Range loop
         if S (I) = ':' then
            return Positive'Value (S (I + 1 .. S'Last));
         end if;
      end loop;
      raise Program_Error with "no ':' in " & S;
   end Trailing_Index;

   function Encode_Fixities
     (Entries : Leander.Parser.Fixity_Entry_Array)
      return Ada.Streams.Stream_Element_Array;

   function Decode_Fixities
     (Bytes : Ada.Streams.Stream_Element_Array)
      return Leander.Parser.Fixity_Entry_Array;

   function Encode_Synonyms return Ada.Streams.Stream_Element_Array;

   procedure Decode_Synonyms (Bytes : Ada.Streams.Stream_Element_Array);

   ---------------------
   -- Encode_Fixities --
   ---------------------

   function Encode_Fixities
     (Entries : Leander.Parser.Fixity_Entry_Array)
      return Ada.Streams.Stream_Element_Array
   is
      use Ada.Strings.Unbounded;
      W : Leander.Byte_Buffers.Writer;
   begin
      W.Put_U32 (Entries'Length);
      for E of Entries loop
         W.Put_String (To_String (E.Operator));
         W.Put_U8 (E.Associativity);
         W.Put_U8 (E.Priority);
      end loop;
      return W.To_Bytes;
   end Encode_Fixities;

   ---------------------
   -- Decode_Fixities --
   ---------------------

   function Decode_Fixities
     (Bytes : Ada.Streams.Stream_Element_Array)
      return Leander.Parser.Fixity_Entry_Array
   is
      use Ada.Strings.Unbounded;
      package BB renames Leander.Byte_Buffers;
      C  : BB.Offset := Bytes'First;
      Cn : constant Natural := BB.Get_U32 (Bytes, C);
   begin
      return R : Leander.Parser.Fixity_Entry_Array (1 .. Cn) do
         for I in R'Range loop
            declare
               Op    : constant String := BB.Get_String (Bytes, C);
               Assoc : constant Natural := BB.Get_U8 (Bytes, C);
               Prio  : constant Natural := BB.Get_U8 (Bytes, C);
            begin
               R (I) :=
                 (Operator      => To_Unbounded_String (Op),
                  Associativity => Assoc,
                  Priority      => Prio);
            end;
         end loop;
      end return;
   end Decode_Fixities;

   ---------------------
   -- Encode_Synonyms --
   ---------------------

   --  Type synonyms are erased by the time anything runs, so an image holds
   --  no trace of them in its values; but a module loaded from an image is
   --  never parsed, so without this a downstream module could not name a
   --  synonym the image's module declared.  Like fixity, they live in one
   --  table for the whole process rather than per environment, so the whole
   --  table travels as a single annotation.

   function Encode_Synonyms return Ada.Streams.Stream_Element_Array is
      package TS renames Leander.Core.Types.Serialize;
      W : Leander.Byte_Buffers.Writer;
   begin
      W.Put_U32 (Leander.Core.Type_Synonyms.Count);
      for I in 1 .. Leander.Core.Type_Synonyms.Count loop
         W.Put_String
           (Leander.Core.To_String
              (Leander.Core.Type_Synonyms.Synonym_Name (I)));
         W.Put_U32 (Leander.Core.Type_Synonyms.Synonym_Arity (I));
         TS.Put (W, Leander.Core.Type_Synonyms.Synonym_Definition (I));
      end loop;
      return W.To_Bytes;
   end Encode_Synonyms;

   ---------------------
   -- Decode_Synonyms --
   ---------------------

   procedure Decode_Synonyms (Bytes : Ada.Streams.Stream_Element_Array) is
      package BB renames Leander.Byte_Buffers;
      package TS renames Leander.Core.Types.Serialize;
      C  : BB.Offset := Bytes'First;
      Cn : constant Natural := BB.Get_U32 (Bytes, C);
   begin
      for I in 1 .. Cn loop
         declare
            Name  : constant String := BB.Get_String (Bytes, C);
            Arity : constant Natural := BB.Get_U32 (Bytes, C);
            Defn  : constant Leander.Core.Types.Reference := TS.Get (Bytes, C);
         begin
            Leander.Core.Type_Synonyms.Add_Expanded
              (Leander.Core.To_Conid (Name), Arity, Defn);
         end;
      end loop;
   end Decode_Synonyms;

   procedure Evaluate_Error (H : Handle'Class);

   procedure Link
     (This : Instance'Class;
      Root : String);
   --  Install Root, and every name it reaches that is not installed yet.
   procedure Evaluate_Error_Char (H : Handle'Class);
   procedure Evaluate_Error_Raise (H : Handle'Class);

   function Try_Load_Image
     (This          : in out Instance'Class;
      Env           : Leander.Environment.Reference;
      Source_Path   : String;
      Full_Coverage : out Boolean)
      return Boolean;
   --  If a sibling "<basename>.skix" of Source_Path exists and is not older
   --  than it, load it into This.Skit_Handle (priming Resolve's existing
   --  Skit_Handle.Lookup fast path so covered bindings never reach
   --  Get_Bound_Calculus) and apply every annotation to Env: ordinary
   --  exports' decoded Schemes (Set_Scheme), and, for a module dumped with
   --  the full declarative metadata described in issue #65, its classes,
   --  data types, instance facts, and fixity declarations too -- applied in
   --  that fixed order once every annotation has been read and bucketed by
   --  kind, regardless of the order the image happens to store them in.
   --  Full_Coverage is set True only if the image carries the version
   --  marker proving it covers all of that (not just an older values/
   --  schemes-only image): the caller uses this to decide whether the
   --  module's source can be skipped entirely, not just supplemented.
   --  Returns whether the image was used at all; on any failure (missing,
   --  stale, corrupt, an unresolved import) this returns False and leaves
   --  This/Env exactly as they were -- the caller falls back to ordinary
   --  from-source, lazy compilation, unchanged.

   ----------
   -- Bind --
   ----------

   procedure Bind
     (This      : in out Instance'Class;
      Name      : String;
      Evaluator : Skit.Primitive_Evaluator_Interface'Class)
   is
      X : constant Skit.Object :=
            This.Skit_Handle.Primitive
              (Evaluator);
   begin
      This.Skit_Handle.Bind (Name, X);
   end Bind;

   -----------
   -- Close --
   -----------

   procedure Close (This : in out Instance'Class) is
   begin
      null;
   end Close;

   -------------
   -- Compile --
   -------------

   procedure Compile
     (This       : in out Instance'Class;
      Expression : String;
      Run_IO     : Boolean := False)
   is

      Enclosing : constant String := Leander.Prelude_Names.Compiling;

      procedure Do_Compile;

      ----------------
      -- Do_Compile --
      ----------------

      procedure Do_Compile is
         use Leander.Core.Inference;
         use Leander.Core.Expressions.Inference;
         Parsed : constant Leander.Syntax.Expressions.Reference :=
                    This.Context.Parse_Expression (Expression);
         Syntax : constant Leander.Syntax.Expressions.Reference :=
                    (if Run_IO
                     then Leander.Syntax.Expressions.Application
                       (Parsed.Location,
                        Leander.Syntax.Expressions.Variable
                          (Parsed.Location,
                           Leander.Prelude_Names.Key ("runIO")),
                        Parsed)
                     else Parsed);
         Core   : constant Leander.Core.Expressions.Reference :=
                    Syntax.To_Core;
         Result : Inference_Context :=
                    Initial_Context (This.Env.Type_Env);

      begin
         Leander.Syntax.Prune;
         Result.Set_Class_Environment
           (Class_Environment_Reference (This.Env));
         Infer (Result, Core);

         --  An expression is evaluated at one type, so every type variable
         --  a numeric class constrains is defaulted, even one its type
         --  mentions: 1 + 2 is an Int (#82).
         if Result.OK then
            Leander.Core.Inference.Defaulting.Default_Ambiguous
              (Result, Result.Current_Predicates, Keep => []);
            Leander.Core.Inference.Defaulting.Check_Instances
              (Result, Result.Current_Predicates);
         end if;
         --  Nothing is installed for an expression that failed, so there
         --  is nothing for the machine to run: the caller has to be told,
         --  or it evaluates an empty stack (issue #117).
         if not Result.OK then
            --  Reported where it was found.
            raise Leander.Compile_Error with Result.Error_Message;
         elsif Result.Rejected then
            --  Already reported, where it was found.
            raise Leander.Compile_Error with
              "rejected: " & Expression;
         else

            Result.Update_Type (Core);

            declare
               function Link (Name : String) return String
               is (This.Env.Link_Name (Name));

               Tree          : constant Leander.Calculus.Tree :=
                 Leander.Calculus.Rename_Free
                   (Core.To_Calculus (Result, This.Env), Link'Access);
               Term          : constant Skit.Terms.Term :=
                 Leander.Calculus.Compile (Tree);
               Compiled_Term : constant Skit.Terms.Term :=
                 Skit.Compiler.Compile (Term);

               function Resolve (Name : String) return Skit.Object
               is (This.Resolve (Name));

            begin
               This.Skit_Handle.Install
                 (Compiled_Term, Resolve'Access);
               Skit.Terms.Reset;
            end;
         end if;
      end Do_Compile;

   begin
      --  All types inferred here are transient (ADR 0001): the surviving
      --  artifact is the off-arena Calculus.Tree installed into the machine.
      Leander.Core.Types.Begin_Scratch;
      --  The expression is parsed in the environment it is evaluated in:
      --  record syntax in it asks that environment about field labels,
      --  and what the parser generates names that module's keys (#222).
      This.Context.New_Environment (This.Env);
      Leander.Prelude_Names.Set_Compiling (This.Env.Name);
      Do_Compile;
      Leander.Prelude_Names.Set_Compiling (Enclosing);
      Leander.Core.Types.End_Scratch;
   exception
      when others =>
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         Leander.Core.Types.End_Scratch;
         raise;
   end Compile;

   ------------
   -- Create --
   ------------

   function Create
     (Size      : Natural;
      User_Data : access Leander.User_Data_Interface'Class)
      return Reference
   is
      Context  : constant Context_Reference :=
                   new Leander.Parser.Parse_Context;
      Prelude_Path : constant String :=
                       Leander.Resources.Resource_Path
                       & "modules/Prelude.hs";
      Env          : Leander.Environment.Reference :=
                   Leander.Environment.Prelude.Create;
      This : constant Reference :=
               new Instance'
                     (Skit_Handle => <>,
                      Env         => Env,
                      Context     => Context,
                      User_Data   => User_Data_Reference (User_Data),
                      IO          => Leander.IO.Local_IO,
                      Slots       => <>,
                      Error_Text  => <>,
                      Error_Kind  => <>,
                      Failure     => <>,
                      Echo        => <>,
                      Reported    => <>);
      Full_Coverage : Boolean;
   begin
      This.Skit_Handle :=
        Skit.Handles.New_Handle
          (Core_Size => Size,
           User_Data => This);
      Leander.Primitives.Load_Primitives (This.Skit_Handle);

      This.Bind
        ("#error",
         Binding_Instance'
           (Argument_Count => 1,
            Result_Count   => 1,
            Arg_Types      => [String_Type],
            Res_Types      => [Boolean_Type],
            Eval           => Evaluate_Error'Access));

      --  error's message, a character at a time.  A string cannot cross
      --  the primitive interface once it has been evaluated (Send_Value
      --  reads only the shape of an unevaluated literal), but each
      --  character is an evaluated Int by the time it gets here.
      This.Bind
        ("#errorChar",
         Binding_Instance'
           (Argument_Count => 2,
            Result_Count   => 1,
            Arg_Types      => [Integer_Type, Integer_Type],
            Res_Types      => [Integer_Type],
            Eval           => Evaluate_Error_Char'Access));
      This.Bind
        ("#errorRaise",
         Binding_Instance'
           (Argument_Count => 1,
            Result_Count   => 1,
            Arg_Types      => [Integer_Type],
            Res_Types      => [Integer_Type],
            Eval           => Evaluate_Error_Raise'Access));

      --  Attempt a full offline load first: Env starts out as the hand-built
      --  Prelude scaffold (the builtin ()/(,)/Bool/[] types -- Prelude.hs's
      --  own source never declares these; see
      --  Leander.Environment.Prelude.Create), and a complete, fresh sibling
      --  .skix supplies everything else (classes, instances, data types,
      --  fixity, and every compiled value) without ever opening Prelude.hs.
      --  Registering the result lets a later Load_Module ("Prelude") --
      --  e.g. from a downstream module's own import -- reuse it too,
      --  instead of re-parsing. Anything short of complete coverage (no
      --  image, a stale one, or an older values/schemes-only image) falls
      --  back to the ordinary full source parse and today's supplement-only
      --  priming, unchanged.
      if This.Try_Load_Image (Env, Prelude_Path, Full_Coverage)
        and then Full_Coverage
      then
         Context.Register_Loaded_Module ("Prelude", Env, Prelude_Path);
      else
         Env := Context.Load_Module (Prelude_Path);
         This.Env := Env;
         if This.Try_Load_Image (Env, Prelude_Path, Full_Coverage) then
            null;
         end if;
      end if;

      return This;
   end Create;

   -------------------------
   -- Current_Environment --
   -------------------------

   function Current_Environment
     (This : Instance'Class)
      return String
   is
   begin
      return This.Env.Name;
   end Current_Environment;

   -----------------
   -- Dump_Module --
   -----------------

   procedure Dump_Module
     (This        : in out Instance'Class;
      Path        : String;
      Source_Path : String;
      Module_Name : String := "module")
   is
      use Ada.Strings.Unbounded;
      use type Leander.Core.Type_Env.Nullable_Scheme_Reference;

      Ids       : constant Leander.Names.Name_Array := This.Env.Value_Names;
      Classes   : constant Leander.Environment.Type_Class_Array :=
                    This.Env.Own_Classes;
      Data_Types_List : constant Leander.Environment.Data_Type_Array :=
                    This.Env.Own_Data_Types;
      Instances : constant Leander.Core.Type_Instances.Reference_Array :=
                    This.Env.Own_Instances;

      Extra_Count : constant Natural :=
        Classes'Length + Data_Types_List'Length + Instances'Length + 3;

      Exports : Skit.Handles.Images.Name_Array (1 .. Ids'Length + Extra_Count);
      Count   : Natural := 0;

      Fixity_Name  : constant String := Fixity_Prefix & Module_Name;
      Synonym_Name : constant String := Synonym_Prefix & Module_Name;
      Meta_Name    : constant String := Meta_Prefix & Module_Name;

      function Annotation_Of (Export_Name : String)
        return Ada.Streams.Stream_Element_Array;

      -------------------
      -- Annotation_Of --
      -------------------

      function Annotation_Of (Export_Name : String)
        return Ada.Streams.Stream_Element_Array
      is
      begin
         if Export_Name = Meta_Name then
            declare
               W : Leander.Byte_Buffers.Writer;
            begin
               W.Put_U8 (Meta_Version);
               for B of Source_Record (Source_Path) loop
                  W.Put_U8 (Natural (B));
               end loop;
               W.Put_U8 (Boolean'Pos (This.Env.Exports_Everything));
               for Space in Leander.Environment.Export_Space loop
                  declare
                     Exported : constant Leander.Names.Name_Array :=
                                  This.Env.Export_Names (Space);
                  begin
                     W.Put_U32 (Exported'Length);
                     for N of Exported loop
                        W.Put_String (Leander.Names.To_String (N));
                     end loop;
                  end;
               end loop;
               return W.To_Bytes;
            end;
         elsif Export_Name = Fixity_Name then
            return Encode_Fixities (Leander.Parser.All_Fixities);
         elsif Export_Name = Synonym_Name then
            return Encode_Synonyms;
         elsif Has_Prefix (Export_Name, Class_Prefix) then
            return Leander.Core.Type_Classes.Serialize.Encode
              (Classes (Trailing_Index (Export_Name)));
         elsif Has_Prefix (Export_Name, Data_Type_Prefix) then
            return Leander.Data_Types.Serialize.Encode
              (Data_Types_List (Trailing_Index (Export_Name)));
         elsif Has_Prefix (Export_Name, Instance_Prefix) then
            return Leander.Core.Type_Instances.Serialize.Encode
              (Instances (Trailing_Index (Export_Name)));
         else
            declare
               Scheme : constant
                 Leander.Core.Type_Env.Nullable_Scheme_Reference :=
                    This.Env.Type_Env.Lookup
                      (Leander.Names.To_Leander_Name
                         (This.Env.Local_Name (Export_Name)));
            begin
               if Scheme = null then
                  return Ada.Streams.Stream_Element_Array'
                    (1 .. 0 => <>);
               else
                  return Leander.Core.Schemes.Serialize.Encode
                    (Leander.Core.Schemes.Reference (Scheme));
               end if;
            end;
         end if;
      end Annotation_Of;

   begin
      --  An image's export set is this module's link surface, not its API
      --  surface, so it is deliberately NOT filtered through
      --  Is_Exported (see issue #66). In the full-coverage path
      --  (Handles.Create) the module's source is never opened, so its
      --  environment has Bindings = null and no Values at all, and
      --  Skit_Handle.Lookup -- primed from exactly these names -- is the
      --  only way anything in the image can be reached. An export list
      --  says what another module may write; it has no business deciding
      --  what the loader can still find.
      --
      --  This costs nothing today: a module with no export list exports
      --  all of its own declarations anyway, and the one kind of name
      --  Is_Exported would additionally withhold -- a #-prefixed
      --  primitive -- is already skipped below via Is_Primitive_Function.
      --  It becomes load-bearing once the Prelude carries a list of its
      --  own, which is the point at which to re-test an image round trip.
      --
      --  Binding_Groups.Varids (behind Value_Names) over-approximates: it
      --  also surfaces clause-pattern variables from equation desugaring
      --  (e.g. the "xs" in "map f (x:xs) = ..."), which have no top-level
      --  value of their own. Variable_Binding_Exists is the same guard
      --  Resolve itself checks before raising, so filtering on it here
      --  keeps exactly the names Resolve can actually compile.
      for Id of Ids loop
         declare
            Name : constant String := Leander.Names.To_String (Id);
         begin
            if This.Env.Variable_Binding_Exists (Name) then
               declare
                  Value : Skit.Object;
               begin
                  --  Resolve is called as a statement, not a declaration
                  --  initializer: an exception raised while elaborating a
                  --  block's declarative part is NOT caught by that same
                  --  block's own handler, only by an enclosing one.
                  Value := This.Resolve (This.Env.Link_Name (Name));

                  --  A name bound directly to a bare primitive function
                  --  (a "foreign import ... #name" wrapper) has no export
                  --  representation: Put_Object (unlike Put_Slot) cannot
                  --  emit it as a named import, and nothing needs to look
                  --  it up post-load anyway -- any Prelude function that
                  --  uses it embeds it correctly via a cell slot already.
                  --  Resolve has still bound it into the handle, so those
                  --  embedded references resolve.
                  if not Skit.Is_Primitive_Function (Value) then
                     Count := Count + 1;
                     Exports (Count) :=
                       To_Unbounded_String (This.Env.Link_Name (Name));
                  end if;
               exception
                  --  A binding that fails to compile (e.g. a latent gap in
                  --  recursive-let compilation never exercised by the
                  --  ordinary REPL/test path, which only forces what a
                  --  given expression actually reaches) is demoted to a
                  --  skipped export, not a fatal dump failure -- mirroring
                  --  ADR 0002's "Serialize may fail; the referencing
                  --  binding is demoted to an error, the rest proceeds."
                  when others =>
                     Leander.Errors.Report
                       ("", 0, 0,
                        "Dump_Module: skipping """ & Name
                        & """, failed to compile",
                        Is_Warning => True);
               end;
            end if;
         end;
      end loop;

      --  Synthetic bookkeeping exports carrying this module's own
      --  declarative metadata (classes, data types, instance facts,
      --  fixity), namespaced per module, plus a version marker Try_Load_
      --  Image uses to tell a fully-covering image apart from an older
      --  values/schemes-only one -- see the Class_Prefix &c. comment above.
      for I in Classes'Range loop
         declare
            Name : constant String := Class_Prefix & Module_Name & ":" & Img (I);
         begin
            This.Skit_Handle.Bind (Name, Skit.Combinators.I);
            Count := Count + 1;
            Exports (Count) := To_Unbounded_String (Name);
         end;
      end loop;

      for I in Data_Types_List'Range loop
         declare
            Name : constant String :=
              Data_Type_Prefix & Module_Name & ":" & Img (I);
         begin
            This.Skit_Handle.Bind (Name, Skit.Combinators.I);
            Count := Count + 1;
            Exports (Count) := To_Unbounded_String (Name);
         end;
      end loop;

      for I in Instances'Range loop
         declare
            Name : constant String :=
              Instance_Prefix & Module_Name & ":" & Img (I);
         begin
            This.Skit_Handle.Bind (Name, Skit.Combinators.I);
            Count := Count + 1;
            Exports (Count) := To_Unbounded_String (Name);
         end;
      end loop;

      This.Skit_Handle.Bind (Fixity_Name, Skit.Combinators.I);
      Count := Count + 1;
      Exports (Count) := To_Unbounded_String (Fixity_Name);

      This.Skit_Handle.Bind (Synonym_Name, Skit.Combinators.I);
      Count := Count + 1;
      Exports (Count) := To_Unbounded_String (Synonym_Name);

      This.Skit_Handle.Bind (Meta_Name, Skit.Combinators.I);
      Count := Count + 1;
      Exports (Count) := To_Unbounded_String (Meta_Name);

      Skit.Handles.Images.Write
        (This.Skit_Handle, Path, Exports (1 .. Count), Module_Name,
         Annotation_Of'Access);
   end Dump_Module;

   --------------
   -- Evaluate --
   --------------

   procedure Evaluate
     (This       : in out Instance'Class;
      Expression : String;
      Run_IO     : Boolean := False)
   is
   begin
      This.Compile (Expression, Run_IO);
      This.Skit_Handle.Evaluate;
   end Evaluate;

   --------------------
   -- Evaluate_Error --
   --------------------

   procedure Evaluate_Error (H : Handle'Class) is
      Message : constant String :=
        H.Get_Slot (1);
   begin
      H.H.Failure := Error_Call;
      raise Leander.Runtime_Error with Message;
   end Evaluate_Error;

   -------------------------
   -- Evaluate_Error_Char --
   -------------------------

   procedure Evaluate_Error_Char (H : Handle'Class) is
      Code : constant Integer := H.Get_Slot (1);
   begin
      --  Slot 2 is the count so far, there only to make the calls happen
      --  in order.
      if Code = Match_Failure_Mark then
         H.H.Error_Kind := Match_Failure;
      elsif Code = IO_Failure_Mark then
         H.H.Error_Kind := Uncaught_IO_Error;
      elsif Code = 0
        and then Ada.Strings.Unbounded.Length (H.H.Error_Text) = 0
      then
         --  A guard's failure, which can only be built as a call of
         --  error: see Match_Failure_Mark.
         H.H.Error_Kind := Match_Failure;
      else
         Ada.Strings.Unbounded.Append
           (H.H.Error_Text,
            (if Code in 0 .. 255 then Character'Val (Code) else '?'));
      end if;
      H.Set_Slot (1, Integer'(0));
   end Evaluate_Error_Char;

   --------------------------
   -- Evaluate_Error_Raise --
   --------------------------

   procedure Evaluate_Error_Raise (H : Handle'Class) is
      Message : constant String :=
                  Ada.Strings.Unbounded.To_String (H.H.Error_Text);
   begin
      H.H.Error_Text := Ada.Strings.Unbounded.Null_Unbounded_String;
      H.H.Failure := H.H.Error_Kind;
      H.H.Error_Kind := Error_Call;
      raise Leander.Runtime_Error with Message;
   end Evaluate_Error_Raise;

   --------------
   -- Get_Slot --
   --------------

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return Boolean
   is
   begin
      return This.Slots (Slot).Boolean_Value;
   end Get_Slot;

   --------------
   -- Get_Slot --
   --------------

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return String
   is
   begin
      return Ada.Strings.Unbounded.to_string
        (This.Slots (Slot).String_Value);
   end Get_Slot;

   --------------
   -- Get_Slot --
   --------------

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return Integer
   is
   begin
      return This.Slots (Slot).Integer_Value;
   end Get_Slot;

   ----------------
   -- Infer_Type --
   ----------------

   function Infer_Type
     (This       : in out Instance'Class;
      Expression : String)
      return String
   is

      Enclosing : constant String := Leander.Prelude_Names.Compiling;

      function Do_Infer_Type return String;

      -------------------
      -- Do_Infer_Type --
      -------------------

      function Do_Infer_Type return String is
         use Leander.Core.Inference;
         use Leander.Core.Expressions.Inference;
         Syntax : constant Leander.Syntax.Expressions.Reference :=
                    This.Context.Parse_Expression (Expression);
         Core   : constant Leander.Core.Expressions.Reference :=
                    Syntax.To_Core;
         Result : Inference_Context :=
                    Initial_Context (This.Env.Type_Env);
      begin
         Result.Set_Class_Environment
           (Class_Environment_Reference (This.Env));
         Infer (Result, Core);

         --  Whatever the expression's type does not mention is ambiguous,
         --  and is defaulted: print 3, show (1 + 2) (#82).
         if Result.OK then
            Leander.Core.Inference.Defaulting.Default_Ambiguous
              (Result, Result.Current_Predicates,
               Keep => Result.Binding (Core).Apply
                 (Result.Current_Substitution).Get_Tyvars);
            Leander.Core.Inference.Defaulting.Check_Instances
              (Result, Result.Current_Predicates);
         end if;
         if not Result.OK then
            return Result.Error_Message;
         else
            declare
               Ps      : constant Leander.Core.Predicates.Predicate_Array :=
                           Result.Current_Predicates;
               Success : Boolean;
               Reduced : constant Leander.Core.Predicates.Predicate_Array :=
                           Leander.Core.Type_Classes.Class_Environment'Class
                             (This.Env.all).Reduce (Ps, Success);
            begin
               return Leander.Core.Qualified_Types.Qualified_Type
                 ((if Success then Reduced else Ps),
                  Result.Get_Type (Core)).Generate.Show;
            end;
         end if;
      end Do_Infer_Type;

   begin
      --  Transient types only; the result is a formatted string (ADR 0001).
      Leander.Core.Types.Begin_Scratch;
      This.Context.New_Environment (This.Env);
      Leander.Prelude_Names.Set_Compiling (This.Env.Name);
      return Result : constant String := Do_Infer_Type do
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         Leander.Core.Types.End_Scratch;
      end return;
   exception
      when others =>
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         Leander.Core.Types.End_Scratch;
         raise;
   end Infer_Type;

   -----------------
   -- Load_Module --
   -----------------

   procedure Load_Module
     (This : in out Instance'Class;
      Path : String)
   is
   begin
      This.Env := This.Context.Load_Module (Path);
   end Load_Module;

   ---------
   -- Pop --
   ---------

   function Pop
     (This : Instance'Class)
      return String
   is
   begin
      return This.Skit_Handle.Image
        (This.Skit_Handle.Pop);
   end Pop;

   --------------------
   -- Add_Diagnostic --
   --------------------

   procedure Add_Diagnostic
     (This : in out Instance'Class;
      Item : Leander.Diagnostic)
   is
   begin
      This.Reported.Append (Item);
      if This.Echo then
         Ada.Text_IO.Put_Line
           (Ada.Text_IO.Standard_Error, Leander.Errors.Image (Item));
      end if;
   end Add_Diagnostic;

   ---------------------
   -- Set_Diagnostics --
   ---------------------

   procedure Set_Diagnostics
     (This  : in out Instance'Class;
      Items : Leander.Errors.Diagnostic_Vectors.Vector)
   is
   begin
      This.Reported := Items;
   end Set_Diagnostics;

   --------------
   -- Set_Echo --
   --------------

   procedure Set_Echo
     (This : in out Instance'Class;
      Echo : Boolean)
   is
   begin
      This.Echo := Echo;
   end Set_Echo;

   ----------------------
   -- Set_Minimum_Free --
   ----------------------

   procedure Set_Minimum_Free
     (This    : Instance'Class;
      Percent : Natural)
   is
   begin
      This.Skit_Handle.Set_Minimum_Free (Percent);
   end Set_Minimum_Free;

   --------------------
   -- Set_Step_Limit --
   --------------------

   procedure Set_Step_Limit
     (This  : Instance'Class;
      Steps : Skit.Step_Count)
   is
   begin
      This.Skit_Handle.Set_Step_Limit (Steps);
   end Set_Step_Limit;

   -----------------
   -- Steps_Taken --
   -----------------

   function Steps_Taken
     (This : Instance'Class)
      return Skit.Step_Count
   is (This.Skit_Handle.Steps_Taken);

   -------------------
   -- Receive_Value --
   -------------------

   function Receive_Value
     (This   : Instance'Class;
      Index  : Slot_Index)
      return Skit.Object
   is
      Value : constant Foreign_Value := This.Slots (Index);
      H     : constant Skit.Handles.Handle := This.Skit_Handle;
   begin
      case Value.Class is
         when Unit_Type =>
            return Skit.Combinators.I;
         when Boolean_Type =>
            if Value.Boolean_Value then
               return Skit.Combinators.K;
            else
               H.Push (Skit.Combinators.K);
               H.Push (Skit.Combinators.I);
               H.Apply;
               return H.Pop;
            end if;
         when Integer_Type =>
            return Skit.To_Object (Value.Integer_Value);
         when String_Type =>
            declare
               use Ada.Strings.Unbounded;
               S  : constant String :=
                      To_String (Value.String_Value);
            begin
               for Ch of S loop
                  H.Push (H.Lookup ("#cons"));
                  H.Push (Skit.To_Object (Character'Pos (Ch)));
                  H.Apply;
               end loop;
               H.Push (SKit.Combinators.K);
               for I in S'Range loop
                  H.Apply;
               end loop;
               return H.Pop;
            end;
      end case;
   end Receive_Value;

   ------------
   -- Report --
   ------------

   procedure Report
     (This : in out Instance'Class)
   is
   begin
      This.Skit_Handle.Report;
      if False then
         Leander.Core.Report;
         Leander.Syntax.Report;
      end if;
   end Report;

   -------------
   -- Resolve --
   -------------

   function Resolve
     (This : Instance'Class;
      Name : String)
      return Skit.Object
   is
      Binding : constant Skit.Object := This.Skit_Handle.Lookup (Name);
   begin
      if Skit.Is_Undefined (Binding) then
         if not This.Env.Variable_Binding_Exists (Name) then
            raise Program_Error with
              "undefined: " & Name;
         end if;

         Link (This, Name);
         return This.Skit_Handle.Lookup (Name);
      else
         return Binding;
      end if;
   end Resolve;

   ----------
   -- Link --
   ----------

   procedure Link
     (This : Instance'Class;
      Root : String)
   is
      --  Installing a term resolves every name it refers to first, so names
      --  that refer to each other -- two instance dictionaries whose
      --  methods use one another, say -- cannot be installed one at a time
      --  (issue #130).  Instead, the names not yet installed that Root
      --  reaches are split into strongly connected components (Tarjan),
      --  and each component is installed as it closes, which is after
      --  everything it depends on.  A component of one name that does not
      --  refer to itself is installed as before; any other is tied into
      --  one recursive tuple, as Expressions.Recursive_Component does for
      --  mutually recursive bindings, and each name bound to its field.

      type Node is
         record
            Name     : Ada.Strings.Unbounded.Unbounded_String;
            Tree     : Leander.Calculus.Tree;
            Index    : Positive;
            Low      : Positive;
            On_Stack : Boolean;
         end record;

      package Node_Vectors is
        new Ada.Containers.Vectors (Positive, Node);

      package Index_Maps is
        new Ada.Containers.Indefinite_Hashed_Maps
          (Key_Type        => String,
           Element_Type    => Positive,
           Hash            => Ada.Strings.Hash,
           Equivalent_Keys => "=");

      package Positive_Vectors is
        new Ada.Containers.Vectors (Positive, Positive);

      Nodes : Node_Vectors.Vector;
      Index : Index_Maps.Map;
      Stack : Positive_Vectors.Vector;

      function Pending (Name : String) return Boolean
      is (Skit.Is_Undefined (This.Skit_Handle.Lookup (Name))
          and then This.Env.Variable_Binding_Exists (Name));

      function Resolve (Name : String) return Skit.Object
      is (This.Resolve (Name));

      procedure Install
        (Name : String;
         Tree : Leander.Calculus.Tree);

      procedure Install_Group (Members : Positive_Vectors.Vector);

      function Visit (Name : String) return Positive;
      --  The node for Name, after visiting it and what it reaches.

      -------------
      -- Install --
      -------------

      procedure Install
        (Name : String;
         Tree : Leander.Calculus.Tree)
      is
         Term     : constant Skit.Terms.Term :=
                      Leander.Calculus.Compile (Tree);
         Compiled : constant Skit.Terms.Term :=
                      Skit.Compiler.Compile (Term);
         Value    : constant Skit.Object :=
                      This.Skit_Handle.Install (Compiled, Resolve'Access);
      begin
         This.Skit_Handle.Bind (Name, Value);
      end Install;

      -------------------
      -- Install_Group --
      -------------------

      procedure Install_Group (Members : Positive_Vectors.Vector) is
         use Leander.Calculus;
         use Ada.Strings.Unbounded;
         Count    : constant Positive := Natural (Members.Length);
         Group    : constant String :=
                      "$group" & Leander.Names.To_String
                                   (Leander.Names.New_Name);
         Tuple    : constant String :=
                      Leander.Names.To_String (Leander.Names.New_Name);
         Selector : constant String :=
                      Leander.Names.To_String (Leander.Names.New_Name);
         Fields   : Leander.Calculus.Tree := Symbol (Selector);

         function Field (I : Positive) return Leander.Calculus.Tree
         is (Leander.Core.Expressions.Projection (I, Count));

         Body_Tree : Leander.Calculus.Tree;
      begin
         --  Y (\t. (\m1 .. mN. \s. s e1 .. eN) (t pi1) .. (t piN))
         for M of Members loop
            Fields := Apply (Fields, Nodes (M).Tree);
         end loop;
         Body_Tree := Lambda (Selector, Fields);
         for M of reverse Members loop
            Body_Tree := Lambda (To_String (Nodes (M).Name), Body_Tree);
         end loop;
         for I in 1 .. Count loop
            Body_Tree := Apply (Body_Tree, Apply (Symbol (Tuple), Field (I)));
         end loop;

         Install (Group, Apply (Symbol ("Y"), Lambda (Tuple, Body_Tree)));

         for I in 1 .. Count loop
            Install
              (To_String (Nodes (Members (I)).Name),
               Apply (Symbol (Group), Field (I)));
         end loop;
      end Install_Group;

      -----------
      -- Visit --
      -----------

      function Visit (Name : String) return Positive is
         V : constant Positive := Nodes.Last_Index + 1;
      begin
         Nodes.Append
           (Node'
              (Name     => Ada.Strings.Unbounded.To_Unbounded_String (Name),
               Tree     => This.Env.Get_Bound_Calculus (Name),
               Index    => V,
               Low      => V,
               On_Stack => True));
         Index.Insert (Name, V);
         Stack.Append (V);

         for Ref of Leander.Calculus.Free_References (Nodes (V).Tree) loop
            declare
               Ref_Name : constant String := Leander.Names.To_String (Ref);
            begin
               if Index.Contains (Ref_Name) then
                  declare
                     W : constant Positive := Index.Element (Ref_Name);
                  begin
                     if Nodes (W).On_Stack then
                        Nodes (V).Low :=
                          Positive'Min (Nodes (V).Low, Nodes (W).Index);
                     end if;
                  end;
               elsif Pending (Ref_Name) then
                  declare
                     W : constant Positive := Visit (Ref_Name);
                  begin
                     Nodes (V).Low :=
                       Positive'Min (Nodes (V).Low, Nodes (W).Low);
                  end;
               end if;
            end;
         end loop;

         if Nodes (V).Low = Nodes (V).Index then
            declare
               Members : Positive_Vectors.Vector;
            begin
               loop
                  declare
                     W : constant Positive := Stack.Last_Element;
                  begin
                     Stack.Delete_Last;
                     Nodes (W).On_Stack := False;
                     Members.Prepend (W);
                     exit when W = V;
                  end;
               end loop;

               if Natural (Members.Length) = 1
                 and then not Leander.Calculus.Has_Reference
                   (Nodes (V).Tree, Name)
               then
                  Install (Name, Nodes (V).Tree);
               else
                  Install_Group (Members);
               end if;
            end;
         end if;

         return V;
      end Visit;

      Root_Node : constant Positive := Visit (Root);
      pragma Unreferenced (Root_Node);
   begin
      null;
   end Link;

   ----------------
   -- Send_Value --
   ----------------

   procedure Send_Value
     (This   : in out Instance'Class;
      Index  : Slot_Index;
      F_Type : Foreign_Type;
      Value  : Skit.Object)
   is
      use type Skit.Object;
      F_Value : Foreign_Value;
   begin
      case F_Type.Class is
         when Unit_Type =>
            F_Value := (Class => Unit_Type);
         when Boolean_Type =>
            F_Value := (Boolean_Type, Value = Skit.Combinators.K);
         when Integer_Type =>
            F_Value := (Integer_Type, Skit.To_Integer (Value));
         when String_Type =>
            declare
               use Ada.Strings.Unbounded;
               It : Skit.Object := Value;
               S  : Unbounded_String;
            begin
               while It /= Skit.Combinators.K loop
                  declare
                     Code : constant Skit.Object :=
                              This.Skit_Handle.Right
                                (This.Skit_Handle.Left (It));
                  begin
                     Append (S, Character'Val (Skit.To_Integer (Code)));
                     It := This.Skit_Handle.Right (It);
                  end;
               end loop;
               F_Value := (String_Type, S);
            end;
      end case;
      This.Slots (Index) := F_Value;
   end Send_Value;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : Boolean)
   is
   begin
      This.Slots (Slot) := (Boolean_Type, Value);
   end Set_Slot;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : String)
   is
   begin
      This.Slots (Slot) :=
        (String_Type, Ada.Strings.Unbounded.To_Unbounded_String (Value));
   end Set_Slot;

   --------------
   -- Set_Slot --
   --------------

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : Integer)
   is
   begin
      This.Slots (Slot) := (Integer_Type, Value);
   end Set_Slot;

   --------------------
   -- Try_Load_Image --
   --------------------

   function Try_Load_Image
     (This          : in out Instance'Class;
      Env           : Leander.Environment.Reference;
      Source_Path   : String;
      Full_Coverage : out Boolean)
      return Boolean
   is
      Image_Path : constant String :=
                     Ada.Directories.Compose
                       (Ada.Directories.Containing_Directory
                          (Ada.Directories.Full_Name (Source_Path)),
                        Ada.Directories.Base_Name (Source_Path),
                        "skix");

      package Data_Type_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Data_Types.Reference, Leander.Data_Types."=");
      package Type_Class_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Core.Type_Classes.Reference,
         Leander.Core.Type_Classes."=");
      package Type_Instance_Vectors is new Ada.Containers.Vectors
        (Positive, Leander.Core.Type_Instances.Reference,
         Leander.Core.Type_Instances."=");

      --  Annotations arrive in whatever order the image happens to store
      --  them in (not necessarily Dump_Module's write order -- see
      --  skit-handles-images.adb, which sorts them by export name), so data
      --  types/classes/instances are buffered here and applied in the fixed
      --  order Environment.Elaborate itself requires (data types, then
      --  classes, then instances) only after Read completes. Fixity has no
      --  such dependency and is applied immediately.
      Pending_Data_Types : Data_Type_Vectors.Vector;
      Pending_Classes    : Type_Class_Vectors.Vector;
      Pending_Instances  : Type_Instance_Vectors.Vector;

      Record_Length : Ada.Streams.Stream_Element_Offset := 0;
      --  The length of the source record, which Image_Matches_Source has
      --  already compared and On_Annotation skips.

      procedure On_Annotation
        (Export_Name : String;
         Bytes       : Ada.Streams.Stream_Element_Array);

      -------------------
      -- On_Annotation --
      -------------------

      procedure On_Annotation
        (Export_Name : String;
         Bytes       : Ada.Streams.Stream_Element_Array)
      is
      begin
         if Has_Prefix (Export_Name, Meta_Prefix) then
            --  Unlike the datatype/class/instance annotations, which have
            --  to wait until every annotation has been read and bucketed,
            --  export state depends on nothing and is applied here.
            --  Image_Matches_Source has already seen that this is a
            --  version 4 payload for this very source, so only the export
            --  state after the record is left to read.
            declare
               package BB renames Leander.Byte_Buffers;
               use type Ada.Streams.Stream_Element_Offset;
               C : BB.Offset := Bytes'First + 1 + Record_Length;
            begin
               Full_Coverage := True;
               if BB.Get_U8 (Bytes, C) = 0 then
                  Env.Start_Exports;
                  for Space in Leander.Environment.Export_Space loop
                     declare
                        Count : constant Natural := BB.Get_U32 (Bytes, C);
                     begin
                        for I in 1 .. Count loop
                           Env.Add_Export
                             (BB.Get_String (Bytes, C), Space);
                        end loop;
                     end;
                  end loop;
               end if;
            end;
         elsif Has_Prefix (Export_Name, Class_Prefix) then
            Pending_Classes.Append
              (Leander.Core.Type_Classes.Serialize.Decode (Bytes));
         elsif Has_Prefix (Export_Name, Data_Type_Prefix) then
            Pending_Data_Types.Append
              (Leander.Data_Types.Serialize.Decode (Bytes));
         elsif Has_Prefix (Export_Name, Instance_Prefix) then
            Pending_Instances.Append
              (Leander.Core.Type_Instances.Serialize.Decode (Bytes));
         elsif Has_Prefix (Export_Name, Fixity_Prefix) then
            for E of Decode_Fixities (Bytes) loop
               Leander.Parser.Add_Fixity
                 (Ada.Strings.Unbounded.To_String (E.Operator),
                  E.Associativity, E.Priority);
            end loop;
         elsif Has_Prefix (Export_Name, Synonym_Prefix) then
            Decode_Synonyms (Bytes);
         else
            --  Exported under its link name; typed under its own.
            Env.Set_Scheme
              (Env.Local_Name (Export_Name),
               Leander.Core.Schemes.Serialize.Decode (Bytes));
         end if;
      end On_Annotation;

   begin
      Full_Coverage := False;

      --  Only an image written for this very source will do (#183): being
      --  newer than it is not enough, once images are kept somewhere other
      --  than beside their sources and two sources can share one, or a
      --  source can be replaced by an older file. Checking reads only the
      --  image's annotations, so a rejected image costs little, and
      --  nothing has been loaded into the handle or Env when it is.
      if not Image_Matches_Source (Image_Path, Source_Path) then
         return False;
      end if;
      Record_Length := Source_Record (Source_Path)'Length;

      Skit.Handles.Images.Read
        (This.Skit_Handle, Image_Path, On_Annotation'Access);

      --  A module's environment can arrive here already partly seeded --
      --  notably Leander.Environment.Prelude.Create's hand-built ()/(,)/
      --  Bool/[] scaffold, which Own_Data_Types (see Dump_Module) exports
      --  right alongside Prelude.hs's own data types -- so re-registering
      --  an already-present class/data type is expected, not an error, and
      --  must be skipped rather than raising on the map's duplicate-key
      --  check.
      for DT of Pending_Data_Types loop
         if not Env.Exists
           (Leander.Names.Leander_Name (DT.Id),
            Leander.Environment.Type_Constructor)
         then
            Env.Data_Type (DT);
         end if;
      end loop;

      for C of Pending_Classes loop
         if not Env.Exists
           (Leander.Names.Leander_Name (C.Id), Leander.Environment.Class_Binding)
         then
            Env.Type_Class (C);
         end if;
      end loop;

      for Inst of Pending_Instances loop
         Env.Type_Instance
           (Class_Id      => Inst.Predicate.Class_Id,
            Constraints   => Inst.Qualifier.Predicates,
            Instance_Type => Inst.Predicate.Get_Type,
            Bindings      => null);
      end loop;

      return True;
   exception
      when others =>
         Full_Coverage := False;
         return False;
   end Try_Load_Image;

   -------------------
   -- Source_Record --
   -------------------

   function Source_Record
     (Source_Path : String)
      return Ada.Streams.Stream_Element_Array
   is (Leander.Source_Records.Source_Record (Source_Path));

   --------------------------
   -- Image_Matches_Source --
   --------------------------

   function Image_Matches_Source
     (Image_Path  : String;
      Source_Path : String)
      return Boolean
   is
   begin
      if not Ada.Directories.Exists (Image_Path)
        or else not Ada.Directories.Exists (Source_Path)
      then
         return False;
      end if;

      --  Declared here rather than in the function's own declarative
      --  part, so that a source that cannot be read gives False through
      --  the handler below rather than an exception.
      declare
         Expected : constant Ada.Streams.Stream_Element_Array :=
                      Source_Record (Source_Path);
         Matches  : Boolean := False;

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array);

         -------------------
         -- On_Annotation --
         -------------------

         procedure On_Annotation
           (Export_Name : String;
            Bytes       : Ada.Streams.Stream_Element_Array)
         is
            use type Ada.Streams.Stream_Element_Array;
            use type Ada.Streams.Stream_Element_Offset;
         begin
            if Has_Prefix (Export_Name, Meta_Prefix)
              and then Bytes'Length > Expected'Length
              and then Natural (Bytes (Bytes'First)) = Meta_Version
            then
               Matches :=
                 Bytes (Bytes'First + 1 .. Bytes'First + Expected'Length)
                   = Expected;
            end if;
         end On_Annotation;

      begin
         Skit.Handles.Images.Read_Annotations
           (Image_Path, On_Annotation'Access);
         return Matches;
      end;
   exception
      when Skit.Handles.Images.Image_Error
         | Ada.Directories.Name_Error
         | Ada.Directories.Use_Error
         =>
         return False;
   end Image_Matches_Source;

   ------------
   -- Set_IO --
   ------------

   procedure Set_IO
     (This : in out Instance'Class;
      IO   : not null Leander.IO.Reference)
   is
   begin
      This.IO := IO;
   end Set_IO;

end Leander.Handles;
