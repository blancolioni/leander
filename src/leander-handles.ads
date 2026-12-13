private with Ada.Containers.Indefinite_Hashed_Maps;
private with Ada.Strings.Hash;
private with Ada.Strings.Unbounded;
with Leander.Environment;
with Leander.Errors;
with Leander.IO;
with Leander.Names;
with Leander.Parser;
with Leander.Values;
with Skit;
private with Skit.Handles;

package Leander.Handles is

   type Instance is new Skit.User_Data_Interface with private;
   type Reference is access all Instance'Class;

   function Create
     (Size      : Natural;
      User_Data : access Leander.User_Data_Interface'Class)
      return Reference;

   function Current_Environment
     (This : Instance'Class)
      return String;

   procedure Iterate_Names
     (This    : Instance'Class;
      Process : not null access procedure (Name : String));
   --  Call Process with the name of each value the handle's module
   --  binds, its own and what its imports brought in, and each name it
   --  declares, such as a type's or a class's, in no particular order,
   --  and possibly more than once: what a REPL completes a name from.

   procedure Evaluate
     (This       : in out Instance'Class;
      Expression : String;
      Run_IO     : Boolean := False);

   procedure Compile
     (This       : in out Instance'Class;
      Expression : String;
      Run_IO     : Boolean := False);
   --  Compile Expression in the handle's module.  With Run_IO, it is an
   --  action, compiled as the Prelude's runIO applied to it, whatever the
   --  module has in scope (#222).

   function Pop
     (This : Instance'Class)
      return String;

   function Last_Failure
     (This : Instance'Class)
      return Leander.Failure_Kind;
   --  The kind of the last failure that raised Runtime_Error.

   function Echo
     (This : Instance'Class)
      return Boolean;

   procedure Set_Echo
     (This : in out Instance'Class;
      Echo : Boolean);

   function Diagnostics
     (This : Instance'Class)
      return Leander.Errors.Diagnostic_Vectors.Vector;

   procedure Set_Diagnostics
     (This  : in out Instance'Class;
      Items : Leander.Errors.Diagnostic_Vectors.Vector);

   procedure Add_Diagnostic
     (This : in out Instance'Class;
      Item : Leander.Diagnostic);
   --  After the operation that reported the rest, and written to standard
   --  error if This echoes diagnostics.

   procedure Set_Step_Limit
     (This  : Instance'Class;
      Steps : Skit.Step_Count);

   procedure Set_Minimum_Free
     (This    : Instance'Class;
      Percent : Natural)
     with Pre => Percent <= 100;

   procedure Set_Timing
     (This    : Instance'Class;
      Enabled : Boolean);

   function Steps_Taken
     (This : Instance'Class)
      return Skit.Step_Count;

   function Infer_Type
     (This       : in out Instance'Class;
      Expression : String)
      return String;

   procedure Load_Module
     (This        : in out Instance'Class;
      Path        : String;
      From_Source : Boolean := False);
   --  Load the module at Path, as Leander.Parser.Load_Module does, and
   --  make it the handle's module.

   procedure Dump_Module
     (This        : in out Instance'Class;
      Path        : String;
      Source_Path : String;
      Module_Name : String := "module");
   --  Compile every top-level binding of the current environment (forcing
   --  each through the same lazy Resolve path Evaluate/Compile already use,
   --  so foreign imports, dictionaries and other transitively-referenced
   --  values are compiled and bound as a side effect) and write a Skit
   --  module image to Path.  Each export whose name has an inferred Scheme
   --  carries it as an opaque Annotations-section payload (see
   --  Leander.Core.Schemes.Serialize); an export without one (a name with
   --  no Type_Env entry) is written with no annotation.
   --
   --  Source_Path names the file the module was compiled from. The image
   --  records its full name and contents, and a hash of it and of every
   --  module it imports, and is loaded later only for exactly that file
   --  with those imports (Leander.Parser.Load_Module). The module must
   --  have been compiled, not built from its own image.

   procedure Cache_Images (This : in out Instance'Class);
   --  Write each loaded module compiled from its source to the image
   --  cache (Leander.Images.Cached_Image_Path), as Dump_Module does, and
   --  prune the module's images there. Does nothing if there is no cache.
   --  Raises nothing; the current environment is left as it was.

   function Image_Matches_Source
     (Image_Path  : String;
      Source_Path : String)
      return Boolean;
   --  Whether the image at Image_Path was written for Source_Path as it is
   --  now: the same full name and the same contents, whenever the file was
   --  written. False for an image that records no source, or another
   --  version of the record, one that is unreadable, and one for another
   --  file or other contents. Reads only the image's annotations, not its
   --  cells. Whether the modules it imports are as they were is decided
   --  when it is loaded.

   function User_Data
     (This : Instance'Class)
      return access User_Data_Interface'Class;

   function IO
     (This : Instance'Class)
      return Leander.IO.Reference;

   procedure Set_IO
     (This : in out Instance'Class;
      IO   : not null Leander.IO.Reference);
   --  Send the program's output to IO rather than the terminal: a test
   --  records it, to see what was written and in what order.

   procedure Report
     (This : in out Instance'Class);

   procedure Close (This : in out Instance'Class);

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : Boolean);

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return Boolean;

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : String);

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return String;

   procedure Set_Slot
     (This  : in out Instance'Class;
      Slot  : Slot_Index;
      Value : Integer);

   function Get_Slot
     (This : Instance'Class;
      Slot : Slot_Index)
      return Integer;

   procedure Bind
     (This      : in out Instance'Class;
      Name      : String;
      Evaluator : Skit.Primitive_Evaluator_Interface'Class);

   Argument_Error : exception renames Leander.Values.Argument_Error;
   --  Raised by Call_Export when the arguments don't match the export's
   --  type: a mistake in the host, not a failure of the program.

   function Environment
     (This : Instance'Class)
      return Leander.Environment.Reference;
   --  The environment of the handle's module.

   function Has_Export
     (This : Instance'Class;
      Name : String)
      return Boolean;

   function Export_Names
     (This : Instance'Class)
      return Leander.Names.Name_Array;
   --  Every foreign export of the handle's module, its imports' included.

   function Export_Has_Type
     (This     : in out Instance'Class;
      Name     : String;
      Expected : String)
      return Boolean
     with Pre => This.Has_Export (Name);
   --  Whether the export Name has the type Expected, written as in
   --  Haskell and read in the handle's module, so that its synonyms are
   --  the module's. Raises Compile_Error if Expected is not a type, and
   --  reports why to the handle's diagnostics.

   function Call_Export
     (This      : in out Instance'Class;
      Name      : String;
      Arguments : Leander.Values.Value_Array)
      return Leander.Values.Value
     with Pre => This.Has_Export (Name);
   --  Apply the export Name to Arguments, evaluate it once, and read the
   --  result back (ADR 0004, section 4). Raises Argument_Error, and runs
   --  nothing, if Arguments don't match the export's type; otherwise fails
   --  as Evaluate does, leaving the stack as it was.

   procedure Evaluate_Export
     (This      : in out Instance'Class;
      Name      : String;
      Arguments : Skit.Object_Array);
   --  Apply the binding of the foreign export Name to Arguments, and
   --  evaluate it once, leaving the result on the stack: wholly evaluated,
   --  because the binding forces it (ADR 0004). Arguments are not checked
   --  against the export's type. Fails as Evaluate does, and raises
   --  Constraint_Error if the module has no such export.
   --
   --  Linking the binding the first time can collect, so an argument that
   --  is a cell rather than an immediate value has to be made after that:
   --  for Leander.Calls (ADR 0004, step 4) and tests.

   procedure Send_Value
     (This   : in out Instance'Class;
      Index  : Slot_Index;
      F_Type : Foreign_Type;
      Value  : Skit.Object);

   function Receive_Value
     (This   : Instance'Class;
      Index  : Slot_Index)
      return Skit.Object;

   function Debug_Image
     (This : Instance'Class;
      Value : Skit.Object)
      return String;

private

   type Context_Reference is access all Leander.Parser.Parse_Context;

   package Image_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Leander.Environment.Reference,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=",
        "="             => Leander.Environment."=");

   package Name_Owner_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => String,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");
   type User_Data_Reference is access all Leander.User_Data_Interface'Class;

   type Foreign_Value (Class : Foreign_Type_Class := Unit_Type) is
      record
         case Class is
            when Unit_Type =>
               null;
            when Boolean_Type =>
               Boolean_Value : Boolean;
            when Integer_Type =>
               Integer_Value : Integer;
            when String_Type =>
               String_Value  : Ada.Strings.Unbounded.Unbounded_String;
         end case;
      end record;

   type Foreign_Slots is array (Slot_Index) of Foreign_Value;

   type Instance is new Skit.User_Data_Interface with
      record
         Skit_Handle : Skit.Handles.Handle;
         Env         : Leander.Environment.Reference;
         Context     : Context_Reference;
         User_Data   : User_Data_Reference;
         Slots       : Foreign_Slots;
         IO          : Leander.IO.Reference;
         Error_Text  : Ada.Strings.Unbounded.Unbounded_String;
         --  The message #errorChar is building for #errorRaise.
         Error_Kind  : Leander.Failure_Kind := Leander.Error_Call;
         --  The kind of that message, from its mark.
         Failure     : Leander.Failure_Kind := Leander.Error_Call;
         --  The kind of the last failure raised.
         Echo        : Boolean := True;
         Reported    : Leander.Errors.Diagnostic_Vectors.Vector;
         --  What the last operation reported.
         Images      : Image_Maps.Map;
         --  The images whose values the machine holds, and the module
         --  each was read for (Read_Images).
         Image_Names : Name_Owner_Maps.Map;
         --  Each name those images bound, and the module whose image bound
         --  it: what an image written here can import (Dump_Module).
      end record;

   function Echo
     (This : Instance'Class)
      return Boolean
   is (This.Echo);

   function Environment
     (This : Instance'Class)
      return Leander.Environment.Reference
   is (This.Env);

   function Diagnostics
     (This : Instance'Class)
      return Leander.Errors.Diagnostic_Vectors.Vector
   is (This.Reported);

   function Last_Failure
     (This : Instance'Class)
      return Leander.Failure_Kind
   is (This.Failure);

   function User_Data
     (This : Instance'Class)
      return access User_Data_Interface'Class
   is (This.User_Data);

   function Resolve
     (This : Instance'Class;
      Name : String)
      return Skit.Object;

   function IO
     (This : Instance'Class)
      return Leander.IO.Reference
   is (This.IO);

   function Debug_Image
     (This : Instance'Class;
      Value : Skit.Object)
      return String
   is (This.Skit_Handle.Image (Value));

end Leander.Handles;
