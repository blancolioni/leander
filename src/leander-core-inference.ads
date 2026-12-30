private with Ada.Containers.Doubly_Linked_Lists;
with LEander.Core.Predicates;
with Leander.Core.Qualified_Types;
with Leander.Core.Substitutions;
limited with Leander.Core.Type_Classes;
with Leander.Core.Type_Env;
private with Leander.Core.Typeable.Maps;
with Leander.Core.Typeable;
with Leander.Core.Types;
with Leander.Source;

package Leander.Core.Inference is

   type Inference_Context is tagged private;

   function Initial_Context
     (Type_Env : Leander.Core.Type_Env.Reference)
      return Inference_Context;

   type Class_Environment_Reference is
     access constant Leander.Core.Type_Classes.Class_Environment'Class;

   procedure Set_Class_Environment
     (This    : in out Inference_Context;
      Classes : Class_Environment_Reference);
   --  The classes and instances that decide which predicates entail which.
   --  Only a context that has them checks an explicit binding's body
   --  against its signature.

   function Class_Environment
     (This : Inference_Context)
      return Class_Environment_Reference;

   procedure Set_Default_Types
     (This  : in out Inference_Context;
      Types : Leander.Core.Types.Type_Array);
   --  What an ambiguous numeric type may be, in order of preference: a
   --  module's default declaration (Haskell 2010, section 4.3.4).

   procedure Set_Defaulting_Classes
     (This    : in out Inference_Context;
      Classes : Class_Environment_Reference);
   --  The classes that decide which of the default types have the
   --  instances needed, for a context with no Class_Environment.

   function Default_Types
     (This : Inference_Context)
      return Leander.Core.Types.Type_Array;
   --  The Report's (Integer, Double) unless Set_Default_Types says
   --  otherwise, with Int standing in for Integer until #86.

   function Defaulting_Classes
     (This : Inference_Context)
      return Class_Environment_Reference;
   --  Class_Environment, or without that what Set_Defaulting_Classes was
   --  given.

   procedure Save_Type_Env
     (This : in out Inference_Context);

   procedure Save_Type_Env
     (This    : in out Inference_Context;
      New_Env : Leander.Core.Type_Env.Reference);

   procedure Restore_Type_Env
     (This : in out Inference_Context);

   procedure Update_Type_Env
     (This : in out Inference_Context;
      Env  : Leander.Core.Type_Env.Reference);

   function Current_Substitution
     (This : Inference_Context)
      return Leander.Core.Substitutions.Instance;

   procedure Save_Substitution
     (This  : in out Inference_Context;
      Subst : Leander.Core.Substitutions.Instance'Class);

   procedure Save_Predicates
     (This       : in out Inference_Context;
      Predicates : Leander.Core.Predicates.Predicate_Array);

   procedure Clear_Predicates
     (This : in out Inference_Context);

   function Predicate_Count
     (This : Inference_Context)
      return Natural;
   --  How many predicates have been collected so far.  Taken before and
   --  after inferring a binding, the difference identifies the predicates
   --  that binding alone raised.

   procedure Drop_Predicates
     (This : in out Inference_Context;
      From : Positive);
   --  Discard the predicates from index From onwards.  Used to take a
   --  binding's own predicates out of the enclosing context once they have
   --  been split into the ones its scheme retains and the ones that must be
   --  deferred outwards (which are then saved again).

   function Current_Predicates
     (This : Inference_Context)
      return Leander.Core.Predicates.Predicate_Array;

   function Raw_Predicates
     (This : Inference_Context)
      return Leander.Core.Predicates.Predicate_Array;
   --  The saved predicates as they were raised, without the current
   --  substitution applied.  Current_Predicates builds fresh predicates
   --  with the substitution baked into them, which is what a caller that
   --  is about to read a type wants -- but it detaches them from any
   --  later refinement.  A predicate that is being put back for an
   --  enclosing scope to discharge must stay attached, because the
   --  variable it constrains may not be resolved yet.

   function OK (This : Inference_Context) return Boolean;

   procedure Reject (This : in out Inference_Context);
   --  Note a mistake that has been reported but leaves inference sound,
   --  such as a body that does not match its signature: the signature
   --  still types every use, so OK stays True and inference goes on, but
   --  the result must not be run.

   function Rejected (This : Inference_Context) return Boolean;
   function Error_Message (This : Inference_Context) return String;

   function Binding
     (This : Inference_Context;
      Item : not null access constant Leander.Core.Typeable.Abstraction'Class)
      return Core.Types.Reference;

   function Type_Env
     (This : Inference_Context)
      return Core.Type_Env.Reference;

   procedure Bind
     (This  : in out Inference_Context'Class;
      Item  : not null access constant Leander.Core.Typeable.Abstraction'Class;
      To    : Leander.Core.Types.Reference);

   procedure Set_Result
     (This  : in out Inference_Context'Class;
      Ty    : Leander.Core.Types.Reference);

   procedure Error
     (This    : in out Inference_Context'Class;
      Message : String);
   --  Fail This, and report Message with no position.

   procedure Error
     (This    : in out Inference_Context'Class;
      Where   : Leander.Source.Has_Source_Location'Class;
      Message : String);
   --  Fail This, and report Message at Where.

   procedure Add_Error_Context
     (This    : in out Inference_Context'Class;
      Context : String);

   function Get_Type
     (This       : Inference_Context;
      Typeable   : not null access constant Core.Typeable.Abstraction'Class)
      return Leander.Core.Types.Reference;

   function Get_Qualified_Type
     (This       : Inference_Context;
      Typeable   : not null access constant Core.Typeable.Abstraction'Class)
      return Leander.Core.Qualified_Types.Reference;

   procedure Update_Type
     (This  : Inference_Context;
      Root  : not null access
        Leander.Core.Qualified_Types.Has_Qualified_Type'Class);

private

   type Nullable_Type_Reference is
     access constant Leander.Core.Types.Instance'Class;

   package Type_Maps is
     new Leander.Core.Typeable.Maps
       (Nullable_Type_Reference);

   package Type_Lists is
     new Ada.Containers.Doubly_Linked_Lists (Nullable_Type_Reference);

   package Env_Stacks is
     new Ada.Containers.Doubly_Linked_Lists
       (Leander.Core.Type_Env.Reference,
        Leander.Core.Type_Env."=");

   package Predicate_Lists is
     new Ada.Containers.Doubly_Linked_Lists
       (Leander.Core.Predicates.Instance,
        Leander.Core.Predicates."=");

   type Inference_Context is tagged
      record
         Success       : Boolean := True;
         Error_Message : Leander.Names.Leander_Name;
         Expr_Types    : Type_Maps.Map;
         Inferred_Type : Nullable_Type_Reference;
         Type_Env      : Leander.Core.Type_Env.Reference;
         Env_Stack     : Env_Stacks.List;
         Subst         : Leander.Core.Substitutions.Instance :=
                           Leander.Core.Substitutions.Empty;
         Predicates    : Predicate_Lists.List := [];
         Classes       : Class_Environment_Reference;
         Rejected      : Boolean := False;
         Has_Defaults  : Boolean := False;
         Defaults      : Type_Lists.List;
         Default_Classes : Class_Environment_Reference;
      end record;

   function Defaulting_Classes
     (This : Inference_Context)
      return Class_Environment_Reference
   is (if This.Classes /= null then This.Classes else This.Default_Classes);

   function Rejected (This : Inference_Context) return Boolean
   is (This.Rejected);

   function Class_Environment
     (This : Inference_Context)
      return Class_Environment_Reference
   is (This.Classes);

   function OK (This : Inference_Context) return Boolean
   is (This.Success);

   function Error_Message (This : Inference_Context) return String
   is (Leander.Names.To_String (This.Error_Message));

   function Get_Type
     (This     : Inference_Context;
      Typeable : not null access constant Core.Typeable.Abstraction'Class)
      return Leander.Core.Types.Reference
   is (Types.Reference (This.Expr_Types.Element (Typeable)));

   function Type_Env
     (This : Inference_Context)
      return Core.Type_Env.Reference
   is (This.Type_Env);

   function Initial_Context
     (Type_Env : Leander.Core.Type_Env.Reference)
      return Inference_Context
   is (Inference_Context'
         (Type_Env => Type_Env, others => <>));

   function Get_Qualified_Type
     (This       : Inference_Context;
      Typeable   : not null access constant Core.Typeable.Abstraction'Class)
      return Leander.Core.Qualified_Types.Reference
   is (Leander.Core.Qualified_Types.Qualified_Type
       (This.Current_Predicates, This.Get_Type (Typeable)));

end Leander.Core.Inference;
