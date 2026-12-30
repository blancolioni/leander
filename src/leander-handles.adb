with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Streams;
with Ada.Text_IO;
with Leander.Prelude_Names;
with Leander.Images;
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
with Leander.Core.Type_Env;
with Leander.Core.Type_Instances;
with Leander.Core.Type_Instances.Serialize;
with Leander.Core.Types;
with Leander.Core.Tyvars;
with Leander.Data_Types;
with Leander.Data_Types.Serialize;
with Leander.Doubles;
with Leander.Environment.Prelude;
with Leander.Host_Types;
with Leander.Primitives;
with Leander.Resources;
with Leander.Syntax.Expressions;

with Skit.Combinators;
with Skit.Compiler;
with Skit.Handles.Images;
with Skit.Terms;

package body Leander.Handles is

   --  The image format is Leander.Images'.

   Class_Prefix     : String renames Leander.Images.Class_Prefix;
   Data_Type_Prefix : String renames Leander.Images.Data_Type_Prefix;
   Instance_Prefix  : String renames Leander.Images.Instance_Prefix;
   Fixity_Prefix    : String renames Leander.Images.Fixity_Prefix;
   Synonym_Prefix   : String renames Leander.Images.Synonym_Prefix;
   Meta_Prefix      : String renames Leander.Images.Meta_Prefix;
   Foreign_Export_Prefix : String renames
                             Leander.Images.Foreign_Export_Prefix;

   function Has_Prefix (S, Prefix : String) return Boolean
     renames Leander.Images.Has_Prefix;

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

   procedure Evaluate_Error (H : Handle'Class);

   procedure Link
     (This : Instance'Class;
      Root : String);
   --  Install Root, and every name it reaches that is not installed yet.
   procedure Evaluate_Error_Char (H : Handle'Class);
   procedure Evaluate_Error_Raise (H : Handle'Class);

   procedure Read_Images
     (This : in out Instance'Class;
      Env  : Leander.Environment.Reference);
   --  Read into This's machine the values of each module built from its
   --  image (Leander.Parser.Image_Of) that Env is or imports, directly or
   --  not, and that This has not read already. The parser builds a
   --  module's environment once for the process, but every handle has a
   --  machine of its own (#167).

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

   ------------------
   -- Cache_Images --
   ------------------

   procedure Cache_Images (This : in out Instance'Class) is
      use type Leander.Environment.Reference;
      Current : constant Leander.Environment.Reference := This.Env;

      procedure Write (Module, Source_Path : String);
      --  Write the image of Module, compiled from Source_Path.

      -----------
      -- Write --
      -----------

      procedure Write (Module, Source_Path : String) is
         use Ada.Directories;
         Target : constant String :=
                    Leander.Images.Cached_Image_Path (Module, Source_Path);
         Part   : constant String := Target & ".part";
         --  Written under another name first, so that a failure leaves
         --  no image behind, only this.
      begin
         if Target = "" then
            return;
         end if;

         Create_Path (Containing_Directory (Target));

         --  The module is loaded already: this makes it the handle's,
         --  for Dump_Module.
         This.Load_Module (Source_Path);
         if This.Env = null
           or else Leander.Parser.Image_Of (This.Env) /= ""
         then
            return;
         end if;

         This.Dump_Module (Part, Source_Path, Module);
         if Exists (Target) then
            Delete_File (Target);
         end if;
         Rename (Part, Target);
         Leander.Images.Prune_Cache (Containing_Directory (Target));
      exception
         when others =>
            begin
               if Target /= "" and then Exists (Part) then
                  Delete_File (Part);
               end if;
            exception
               when others =>
                  null;
            end;
      end Write;

   begin
      if Leander.Images.Cache_Directory /= "" then
         Leander.Parser.Iterate_Compiled_Modules (Write'Access);
      end if;
      This.Env := Current;
   exception
      when others =>
         This.Env := Current;
   end Cache_Images;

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
              (Result, Result.Current_Predicates, Keep => []);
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
      This.Context.Enter_Module (This.Env);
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
                      Reported    => <>,
                      Images      => <>,
                      Image_Names => <>);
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

      --  The Prelude is loaded as any module is: from its image, if it
      --  has one for it as it is now, and once for the process. Its
      --  values are this handle's to read.
      Env := Context.Load_Module (Prelude_Path);
      This.Env := Env;
      This.Read_Images (Env);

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
        Classes'Length + Data_Types_List'Length + Instances'Length + 4;

      Exports : Skit.Handles.Images.Name_Array (1 .. Ids'Length + Extra_Count);
      Count   : Natural := 0;

      Fixity_Name  : constant String := Fixity_Prefix & Module_Name;
      Synonym_Name : constant String := Synonym_Prefix & Module_Name;
      Meta_Name    : constant String := Meta_Prefix & Module_Name;
      Foreign_Export_Name : constant String :=
                              Foreign_Export_Prefix & Module_Name;

      function Annotation_Of (Export_Name : String)
        return Ada.Streams.Stream_Element_Array;

      function Is_Import (Name : String) return Boolean;
      --  Whether Name, bound in the machine, is another module's value,
      --  which the image imports by name rather than copying (#167): one
      --  that a module this one imports will provide wherever the image is
      --  read, because it exports it from its own image, or has a binding
      --  for it to compile. That takes in the synthetic names, such as
      --  instance dictionaries and class defaults, as well as link names.
      --  A generated name is numbered by this process, and another may
      --  number it differently, so it is copied, as is anything else.

      ---------------
      -- Is_Import --
      ---------------

      function Is_Import (Name : String) return Boolean is
      begin
         if Leander.Names.Is_Generated (Name) then
            return False;
         elsif This.Image_Names.Contains (Name) then
            return This.Image_Names (Name) /= This.Env.Name;
         end if;
         for Import of This.Env.Imported loop
            if Import.Variable_Binding_Exists (Import.Local_Name (Name)) then
               return True;
            end if;
         end loop;
         return False;
      end Is_Import;

      -------------------
      -- Annotation_Of --
      -------------------

      function Annotation_Of (Export_Name : String)
        return Ada.Streams.Stream_Element_Array
      is
      begin
         if Export_Name = Meta_Name then
            return Leander.Images.Encode_Meta
              (Source_Path,
               Leander.Parser.Module_Hash (Source_Path, This.Env),
               Leander.Parser.Module_Imports (This.Env.Name),
               This.Env);
         elsif Export_Name = Fixity_Name then
            return Leander.Images.Encode_Fixities (This.Env.Name);
         elsif Export_Name = Synonym_Name then
            return Leander.Images.Encode_Synonyms (This.Env);
         elsif Export_Name = Foreign_Export_Name then
            return Leander.Images.Encode_Foreign_Exports (This.Env);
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
      --  A module built from its image has no bindings to compile, so an
      --  image of it would have no values.
      if Leander.Parser.Image_Of (This.Env) /= "" then
         raise Program_Error with
           "Dump_Module: " & This.Env.Name & " was loaded from its image";
      end if;

      --  An image's export set is this module's link surface, not its API
      --  surface, so it is deliberately NOT filtered through
      --  Is_Exported (see issue #66). A module built from its image
      --  never has its source opened, so its environment has
      --  Bindings = null and no Values at all, and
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

      This.Skit_Handle.Bind (Foreign_Export_Name, Skit.Combinators.I);
      Count := Count + 1;
      Exports (Count) := To_Unbounded_String (Foreign_Export_Name);

      Skit.Handles.Images.Write
        (This.Skit_Handle, Path, Exports (1 .. Count), Module_Name,
         Annotation_Of'Access, Is_Import'Access);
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

   subtype Type_Ref is Leander.Core.Types.Reference;
   --  Reference alone is a handle in this package.

   --  Values in the machine, as the compiler builds them (ADR 0004,
   --  section 4). Their shapes follow from the Scott encoding and how
   --  constructors compile, and a node read back may be an App (I, x)
   --  indirection, left where the machine updated a node in place:
   --
   --     Int, Char   an integer
   --     Double      a float
   --     True        K
   --     False       K I
   --     ()          I
   --     []          K
   --     x : xs      K (C (C I x) xs)
   --     (a1, .., an)  C (.. (C (C I a1) a2) ..) an
   --
   --  The collector moves cells, and only what is on the machine's stack
   --  survives it: a value is built on the stack, with Push and Apply,
   --  never held in a variable while anything allocates. A result is read
   --  once popped, and reading allocates nothing in the machine.

   function Type_Name (T : Leander.Core.Types.Reference) return String
     renames Leander.Host_Types.Type_Name;

   function Is_Function (T : Leander.Core.Types.Reference) return Boolean
     renames Leander.Host_Types.Is_Function;

   function Is_Action (T : Leander.Core.Types.Reference) return Boolean
     renames Leander.Host_Types.Is_Action;

   function Is_List (T : Leander.Core.Types.Reference) return Boolean
     renames Leander.Host_Types.Is_List;

   function Tuple_Fields
     (T : Leander.Core.Types.Reference)
      return Leander.Core.Types.Type_Array
     renames Leander.Host_Types.Tuple_Fields;

   -----------------
   -- Call_Export --
   -----------------

   pragma Validity_Checks (Off);
   --  An argument or a result may be an infinity or a NaN, which is
   --  invalid data to -gnatVa.

   function Call_Export
     (This      : in out Instance'Class;
      Name      : String;
      Arguments : Leander.Values.Value_Array)
      return Leander.Values.Value
   is
      use Leander.Core.Types;
      use Leander.Values;
      use type Skit.Object;

      Machine   : constant Skit.Handles.Handle := This.Skit_Handle;
      Signature : constant Type_Ref := This.Env.Foreign_Export_Type (Name);

      function Count_Arguments (T : Type_Ref) return Natural
      is (if Is_Function (T) then 1 + Count_Arguments (T.Right) else 0);

      Count     : constant Natural := Count_Arguments (Signature);
      Parameter : Type_Array (1 .. Count) := [others => Signature];
      Result    : Type_Ref := Signature;
      Pushed    : Natural := 0;
      --  What this call has put on the machine's stack and not yet
      --  applied, to take off again if building fails.

      function Matches (Item : Value; T : Type_Ref) return Boolean;
      --  Whether Item is a value of type T.

      procedure Push (X : Skit.Object);
      procedure Apply;
      procedure Build (Item : Value);
      --  Leave Item in the machine on top of the stack.

      function Read
        (X : Skit.Object;
         T : Type_Ref)
         return Value;
      --  The value of type T that X, wholly evaluated, is.

      -----------
      -- Apply --
      -----------

      procedure Apply is
      begin
         Machine.Apply;
         Pushed := Pushed - 1;
      end Apply;

      -----------
      -- Build --
      -----------

      procedure Build (Item : Value) is
         use Skit.Combinators;
      begin
         case Kind (Item) is
            when Unit_Kind =>
               Push (I);
            when Integer_Kind =>
               Push (Skit.To_Object (To_Integer (Item)));
            when Double_Kind =>
               Push (Leander.Doubles.From_Double (To_Double (Item)));
            when Character_Kind =>
               Push (Skit.To_Object (Character'Pos (To_Character (Item))));
            when Boolean_Kind =>
               Push (K);
               if not To_Boolean (Item) then
                  Push (I);
                  Apply;
               end if;
            when List_Kind =>
               --  K and C (C I x) for each element, then [], then each
               --  cell applied from the last.
               for Index in 1 .. Length (Item) loop
                  Push (K);
                  Push (C);
                  Push (C);
                  Push (I);
                  Apply;
                  Build (Element (Item, Index));
                  Apply;
                  Apply;
               end loop;
               Push (K);
               for Index in 1 .. Length (Item) loop
                  Apply;
                  Apply;
               end loop;
            when Tuple_Kind =>
               --  One C for each field, then I, each field applied in
               --  turn to the C below it.
               for Index in 1 .. Length (Item) loop
                  Push (C);
               end loop;
               Push (I);
               for Index in 1 .. Length (Item) loop
                  Apply;
                  Build (Element (Item, Index));
                  Apply;
               end loop;
         end case;
      end Build;

      -------------
      -- Matches --
      -------------

      function Matches (Item : Value; T : Type_Ref) return Boolean is
      begin
         if T.Is_Constructor then
            declare
               Type_Image : constant String := Type_Name (T);
            begin
               return (if Type_Image = "Int"
                       then Kind (Item) = Integer_Kind
                         and then Long_Long_Integer (To_Integer (Item))
                                    in Skit.Min_Integer .. Skit.Max_Integer
                       elsif Type_Image = "Double"
                       then Kind (Item) = Double_Kind
                       elsif Type_Image = "Char"
                       then Kind (Item) = Character_Kind
                       elsif Type_Image = "Bool"
                       then Kind (Item) = Boolean_Kind
                       else Kind (Item) = Unit_Kind);
            end;
         elsif Is_List (T) then
            return Kind (Item) = List_Kind
              and then (for all Index in 1 .. Length (Item) =>
                          Matches (Element (Item, Index), T.Right));
         else
            declare
               Fields : constant Type_Array := Tuple_Fields (T);
            begin
               return Kind (Item) = Tuple_Kind
                 and then Length (Item) = Fields'Length
                 and then (for all Index in Fields'Range =>
                             Matches (Element (Item, Index),
                                      Fields (Index)));
            end;
         end if;
      end Matches;

      ----------
      -- Push --
      ----------

      procedure Push (X : Skit.Object) is
      begin
         Machine.Push (X);
         Pushed := Pushed + 1;
      end Push;

      ----------
      -- Read --
      ----------

      function Read
        (X : Skit.Object;
         T : Type_Ref)
         return Value
      is
         use Skit.Combinators;

         function Skip (Y : Skit.Object) return Skit.Object;
         --  Y without the indirections in front of it.

         function Is_App_Of
           (Y    : Skit.Object;
            Head : Skit.Object)
            return Boolean
         is (Skit.Is_Application (Y)
             and then Skip (Machine.Left (Y)) = Head);
         --  Whether Y is Head applied to something.

         procedure Unexpected with No_Return;

         ----------
         -- Skip --
         ----------

         function Skip (Y : Skit.Object) return Skit.Object is
            Z : Skit.Object := Y;
         begin
            while Skit.Is_Application (Z) and then Machine.Left (Z) = I
            loop
               Z := Machine.Right (Z);
            end loop;
            return Z;
         end Skip;

         ----------------
         -- Unexpected --
         ----------------

         procedure Unexpected is
         begin
            raise Program_Error with
              "foreign export " & Name & ": a result of type " & T.Show
              & " is not as Leander builds one";
         end Unexpected;

         Y : Skit.Object := Skip (X);

      begin
         if T.Is_Constructor then
            declare
               Type_Image : constant String := Type_Name (T);
            begin
               if Type_Image = "()" then
                  return Unit;
               elsif Type_Image = "Bool" then
                  if Y = K then
                     return To_Value (True);
                  elsif Is_App_Of (Y, K)
                    and then Skip (Machine.Right (Y)) = I
                  then
                     return To_Value (False);
                  end if;
               elsif Type_Image = "Double" then
                  if Skit.Is_Float (Y) then
                     return To_Value (Leander.Doubles.To_Double (Y));
                  end if;
               elsif Skit.Is_Integer (Y) then
                  if Type_Image = "Int" then
                     return To_Value (Skit.To_Integer (Y));
                  elsif Skit.To_Integer (Y) in 0 .. 255 then
                     return To_Value (Character'Val (Skit.To_Integer (Y)));
                  else
                     raise Constraint_Error with
                       "foreign export " & Name & ": a character outside"
                       & " Latin-1";
                  end if;
               end if;
               Unexpected;
            end;

         elsif Is_List (T) then
            declare
               package Value_Vectors is
                 new Ada.Containers.Vectors (Positive, Value);
               Items : Value_Vectors.Vector;
            begin
               while Y /= K loop
                  --  K (C (C I x) xs)
                  if not Is_App_Of (Y, K) then
                     Unexpected;
                  end if;
                  declare
                     Cell : constant Skit.Object :=
                              Skip (Machine.Right (Y));
                  begin
                     if not Skit.Is_Application (Cell)
                       or else not Is_App_Of (Machine.Left (Cell), C)
                     then
                        Unexpected;
                     end if;
                     declare
                        Head : constant Skit.Object :=
                                 Skip (Machine.Right (Machine.Left (Cell)));
                     begin
                        if not Skit.Is_Application (Head)
                          or else not Is_App_Of (Machine.Left (Head), C)
                          or else Skip (Machine.Right (Machine.Left (Head)))
                                    /= I
                        then
                           Unexpected;
                        end if;
                        Items.Append (Read (Machine.Right (Head), T.Right));
                     end;
                     Y := Skip (Machine.Right (Cell));
                  end;
               end loop;

               declare
                  Result : Value_Array (1 .. Natural (Items.Length));
               begin
                  for Index in Result'Range loop
                     Result (Index) := Items (Index);
                  end loop;
                  return List (Result);
               end;
            end;

         else
            --  C (.. (C (C I a1) a2) ..) an
            declare
               Fields : constant Type_Array := Tuple_Fields (T);
               Items  : Value_Array (Fields'Range);
            begin
               for Index in reverse Fields'Range loop
                  if not Skit.Is_Application (Y)
                    or else not Is_App_Of (Machine.Left (Y), C)
                  then
                     Unexpected;
                  end if;
                  Items (Index) := Read (Machine.Right (Y), Fields (Index));
                  Y := Skip (Machine.Right (Machine.Left (Y)));
               end loop;
               if Y /= I then
                  Unexpected;
               end if;
               return Tuple (Items);
            end;
         end if;
      end Read;

   begin
      for Index in Parameter'Range loop
         Parameter (Index) := Result.Left.Right;
         Result := Result.Right;
      end loop;
      if Is_Action (Result) then
         Result := Result.Right;
      end if;

      if Arguments'Length /= Count then
         raise Argument_Error with
           "foreign export " & Name & " takes" & Count'Image
           & " arguments, not" & Arguments'Length'Image;
      end if;
      for Index in Parameter'Range loop
         if not Matches (Arguments (Arguments'First + Index - 1),
                         Parameter (Index))
         then
            raise Argument_Error with
              "foreign export " & Name & ": argument" & Index'Image
              & " is not a value of type " & Parameter (Index).Show;
         end if;
      end loop;

      --  Linking the binding the first time can collect, so it comes
      --  first, and nothing is held across it.
      begin
         Push (This.Resolve (This.Env.Foreign_Export_Binding (Name)));
         for Argument of Arguments loop
            Build (Argument);
            Apply;
         end loop;
      exception
         when others =>
            for Index in 1 .. Pushed loop
               declare
                  Discarded : constant Skit.Object := Machine.Pop;
                  pragma Unreferenced (Discarded);
               begin
                  null;
               end;
            end loop;
            raise;
      end;

      --  Evaluate takes the expression off the stack if it fails.
      Machine.Evaluate;
      return Read (Machine.Pop, Result);
   end Call_Export;

   pragma Validity_Checks (On);

   ---------------------
   -- Evaluate_Export --
   ---------------------

   procedure Evaluate_Export
     (This      : in out Instance'Class;
      Name      : String;
      Arguments : Skit.Object_Array)
   is
   begin
      if not This.Env.Has_Foreign_Export (Name) then
         raise Constraint_Error with "no foreign export: " & Name;
      end if;

      This.Skit_Handle.Push
        (This.Resolve (This.Env.Foreign_Export_Binding (Name)));
      for Argument of Arguments loop
         This.Skit_Handle.Push (Argument);
         This.Skit_Handle.Apply;
      end loop;
      This.Skit_Handle.Evaluate;
   end Evaluate_Export;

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
            declare
               Keep : constant Leander.Core.Tyvars.Tyvar_Array :=
                        Result.Binding (Core).Apply
                          (Result.Current_Substitution).Get_Tyvars;
            begin
               Leander.Core.Inference.Defaulting.Default_Ambiguous
                 (Result, Result.Current_Predicates, Keep);
               Leander.Core.Inference.Defaulting.Check_Instances
                 (Result, Result.Current_Predicates, Keep);
            end;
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
      This.Context.Enter_Module (This.Env);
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

   -------------------
   -- Iterate_Names --
   -------------------

   procedure Iterate_Names
     (This    : Instance'Class;
      Process : not null access procedure (Name : String))
   is
   begin
      --  A module built from its image has no values until they are
      --  asked for, only the names it declares, so both are given. A name
      --  can be in both.
      for Name of This.Env.Value_Names loop
         Process (Leander.Names.To_String (Name));
      end loop;
      for Name of This.Env.Declared_Names loop
         Process (Leander.Names.To_String (Name));
      end loop;
   end Iterate_Names;

   -----------------
   -- Load_Module --
   -----------------

   procedure Load_Module
     (This        : in out Instance'Class;
      Path        : String;
      From_Source : Boolean := False)
   is
      use type Leander.Environment.Reference;
   begin
      This.Env := This.Context.Load_Module (Path, From_Source);
      if This.Env /= null then
         This.Read_Images (This.Env);
      end if;
   end Load_Module;

   ---------
   -- Pop --
   ---------

   function Pop
     (This : Instance'Class)
      return String
   is
      Value : constant Skit.Object := This.Skit_Handle.Pop;
   begin
      --  A Double as show writes it, where Skit's image is Ada's.
      return (if Skit.Is_Float (Value)
              then Leander.Doubles.Show (Value)
              else This.Skit_Handle.Image (Value));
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

   ----------------
   -- Set_Timing --
   ----------------

   procedure Set_Timing
     (This    : Instance'Class;
      Enabled : Boolean)
   is
   begin
      This.Skit_Handle.Set_Timing (Enabled);
   end Set_Timing;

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

   ---------------------
   -- Export_Has_Type --
   ---------------------

   function Export_Has_Type
     (This     : in out Instance'Class;
      Name     : String;
      Expected : String)
      return Boolean
   is
      Enclosing : constant String := Leander.Prelude_Names.Compiling;
   begin
      --  The expected type is only compared, so it is transient (ADR
      --  0001), and it is read as the module reads its own types.
      Leander.Core.Types.Begin_Scratch;
      This.Context.Enter_Module (This.Env);
      Leander.Prelude_Names.Set_Compiling (This.Env.Name);
      declare
         Result : constant Boolean :=
                    Leander.Core.Types.Equivalent
                      (This.Context.Parse_Type (Expected),
                       This.Env.Foreign_Export_Type (Name));
      begin
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         Leander.Core.Types.End_Scratch;
         return Result;
      end;
   exception
      when others =>
         Leander.Prelude_Names.Set_Compiling (Enclosing);
         Leander.Core.Types.End_Scratch;
         raise;
   end Export_Has_Type;

   ------------------
   -- Export_Names --
   ------------------

   function Export_Names
     (This : Instance'Class)
      return Leander.Names.Name_Array
   is (This.Env.Foreign_Export_Names);

   ----------------
   -- Has_Export --
   ----------------

   function Has_Export
     (This : Instance'Class;
      Name : String)
      return Boolean
   is (This.Env.Has_Foreign_Export (Name));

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

   --------------------------
   -- Image_Matches_Source --
   --------------------------

   function Image_Matches_Source
     (Image_Path  : String;
      Source_Path : String)
      return Boolean
   is (Leander.Images.Matches_Source (Image_Path, Source_Path));

   -----------------
   -- Read_Images --
   -----------------

   procedure Read_Images
     (This : in out Instance'Class;
      Env  : Leander.Environment.Reference)
   is
      use type Leander.Environment.Reference;

      package Name_Sets is
        new Ada.Containers.Indefinite_Hashed_Sets
          (String, Ada.Strings.Hash, "=");

      Visited : Name_Sets.Set;

      procedure Visit (Module : Leander.Environment.Reference);

      -----------
      -- Visit --
      -----------

      procedure Visit (Module : Leander.Environment.Reference) is
      begin
         if Module = null or else Visited.Contains (Module.Name) then
            return;
         end if;
         Visited.Include (Module.Name);

         for Import of Module.Imported loop
            Visit (Import);
         end loop;

         declare
            Image : constant String := Leander.Parser.Image_Of (Module);
         begin
            if Image /= ""
              and then not (This.Images.Contains (Image)
                            and then This.Images (Image) = Module)
            then
               --  What the image imports from other modules has to be
               --  bound first. Those built from images were read above,
               --  as Module's imports; the rest are compiled here.
               for Name of Skit.Handles.Images.Import_Names (Image) loop
                  declare
                     Import : constant String :=
                                Ada.Strings.Unbounded.To_String (Name);
                  begin
                     if Skit.Is_Undefined
                          (This.Skit_Handle.Lookup (Import))
                     then
                        declare
                           Value : constant Skit.Object :=
                                     This.Resolve (Import);
                        begin
                           pragma Unreferenced (Value);
                        end;
                     end if;
                  exception
                     when Program_Error =>
                        raise Leander.Compile_Error with
                          Image & " imports " & Import
                          & ", which nothing defines";
                  end;
               end loop;
               Skit.Handles.Images.Read (This.Skit_Handle, Image);
               This.Images.Include (Image, Module);
               for Name of Skit.Handles.Images.Export_Names (Image) loop
                  This.Image_Names.Include
                    (Ada.Strings.Unbounded.To_String (Name), Module.Name);
               end loop;
            end if;
         end;
      end Visit;

   begin
      Visit (Env);
   end Read_Images;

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
