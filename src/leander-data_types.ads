with Leander.Calculus;
with Leander.Core.Kinds;
with Leander.Core.Schemes;
with Leander.Core.Types;
with Leander.Names;

package Leander.Data_Types is

   type Instance (<>) is tagged private;
   type Reference is access constant Instance'Class;

   function Id (This : Instance'Class) return Core.Conid;

   function Applied_Type
     (This : Instance'Class)
      return Leander.Core.Types.Reference;

   function Constructor_Count
     (This : Instance'Class)
      return Natural;

   function Constructor_Name
     (This  : Instance'Class;
      Index : Positive)
      return Core.Conid;

   function Constructor_Type
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Core.Schemes.Reference;

   function Constructor_Calculus
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Calculus.Tree;

   function Constructor_Index
     (This : Instance'Class;
      Id   : Core.Conid)
      return Natural;

   function Constructor_Arity
     (This  : Instance'Class;
      Index : Positive)
      return Natural;

   function Scheme_Arity
     (Scheme : Leander.Core.Schemes.Reference)
      return Natural;
   --  The length of the arrow spine of Scheme.  Exposed because the data
   --  type builder and the deriving generators need a constructor's arity
   --  from its scheme alone, before any Instance exists to ask.
   --  The number of fields constructor Index takes, i.e. the length of the
   --  arrow spine of its scheme.  A Scott-encoded value applies each branch
   --  to exactly this many fields, so a branch that fills this slot must
   --  bind exactly this many parameters.

   function Constructor_Labels
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Names.Name_Array;
   --  The field labels of constructor Index, in field order, or none for a
   --  constructor declared positionally (Haskell 2010, section 4.2.1).

   function Constructor_Is_Infix
     (This  : Instance'Class;
      Index : Positive)
      return Boolean;
   --  Whether constructor Index was declared between its two fields, as
   --  in "a :+ b" or "a `C` b" (Haskell 2010, section 4.2.1), so that a
   --  derived Show and Read write and read it infix (section 11.4).

   function Label_Position
     (This  : Instance'Class;
      Index : Positive;
      Label : String)
      return Natural;
   --  Which field of constructor Index Label names, or 0 if it has no such
   --  field.

   function Has_Label
     (This  : Instance'Class;
      Label : String)
      return Boolean;
   --  Whether any constructor of the type has a field Label.

   function Labels
     (This : Instance'Class)
      return Leander.Names.Name_Array;
   --  Every field label of the type, each once, in the order declared.

   function Is_Newtype (This : Instance'Class) return Boolean;
   --  True for a type declared with 'newtype' rather than 'data'.  Such a
   --  type has exactly one constructor of exactly one field, and carries no
   --  representation of its own: a value of the newtype *is* the value of
   --  its field.  The constructor compiles to the identity, and matching it
   --  binds the field directly to the scrutinee rather than dispatching
   --  through a Scott-encoded continuation.

private

   type Label_Array is access constant Leander.Names.Name_Array;

   type Con_Record is
      record
         Con_Name : Core.Conid;
         Con_Type : Leander.Core.Schemes.Reference;
         Con_Defn : Leander.Calculus.Tree;
         Labels   : Label_Array;
         --  Null for a constructor without labels.
         Infix    : Boolean;
      end record;

   type Con_Array is array (Positive range <>) of Con_Record;

   type Instance (Con_Count : Positive) is tagged
      record
         Id         : Core.Conid;
         Tycon      : Leander.Core.Types.Reference;
         Applied    : Leander.Core.Types.Reference;
         Kind       : Leander.Core.Kinds.Kind;
         Is_Newtype : Boolean;
         Cons       : Con_Array (1 .. Con_Count);
      end record;

   function Id (This : Instance'Class) return Core.Conid
   is (This.Id);

   function Applied_Type
     (This : Instance'Class)
      return Leander.Core.Types.Reference
   is (This.Applied);

   function Constructor_Count
     (This : Instance'Class)
      return Natural
   is (This.Con_Count);

   function Constructor_Name
     (This  : Instance'Class;
      Index : Positive)
      return Core.Conid
   is (This.Cons (Index).Con_Name);

   function Constructor_Type
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Core.Schemes.Reference
   is (This.Cons (Index).Con_Type);

   function Constructor_Calculus
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Calculus.Tree
   is (This.Cons (Index).Con_Defn);

   function Is_Newtype (This : Instance'Class) return Boolean
   is (This.Is_Newtype);

   function Constructor_Labels
     (This  : Instance'Class;
      Index : Positive)
      return Leander.Names.Name_Array
   is (if This.Cons (Index).Labels = null then []
       else This.Cons (Index).Labels.all);

   function Constructor_Is_Infix
     (This  : Instance'Class;
      Index : Positive)
      return Boolean
   is (This.Cons (Index).Infix);

end Leander.Data_Types;
