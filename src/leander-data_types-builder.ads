private with Ada.Containers.Vectors;

package Leander.Data_Types.Builder is

   type Data_Type_Builder is tagged private;

   procedure Start
     (This       : in out Data_Type_Builder'Class;
      Ty         : Leander.Core.Types.Reference;
      Is_Newtype : Boolean := False);
   --  Is_Newtype requires exactly one constructor of exactly one field; the
   --  caller checks that, since it is the one that can report a source
   --  location.  See Leander.Data_Types.Is_Newtype.

   procedure Add_Con
     (This   : in out Data_Type_Builder'Class;
      Name   : Leander.Core.Conid;
      Scheme : Leander.Core.Schemes.Reference;
      Labels : Leander.Names.Name_Array := [];
      Infix  : Boolean := False);
   --  Labels names the constructor's fields in order, for a constructor
   --  declared with field labels; otherwise it is empty.  Infix is set
   --  for a constructor declared between its two fields, as in
   --  "a :+ b" or "a `C` b".

   procedure Build
     (This   : in out Data_Type_Builder'Class);

   function Data_Type
     (This : Data_Type_Builder'Class)
      return Reference;

private

   type Nullable_Scheme_Reference is
     access constant Leander.Core.Schemes.Instance'Class;

   type Con_Scheme is
      record
         Id     : Core.Conid;
         Scheme : Nullable_Scheme_Reference;
         Labels : Label_Array;
         Infix  : Boolean;
      end record;

   package Con_Record_Vectors is
     new Ada.Containers.Vectors (Positive, Con_Scheme);

   type Nullable_Type_Reference is
     access constant Leander.Core.Types.Instance'Class;

   type Nullable_Data_Type is access constant Instance'Class;

   type Data_Type_Builder is tagged
      record
         Id      : Core.Conid;
         Tycon   : Nullable_Type_Reference;
         Applied : Nullable_Type_Reference;
         Kind    : Leander.Core.Kinds.Kind;
         Newtype : Boolean := False;
         Cons    : Con_Record_Vectors.Vector;
         DT      : Nullable_Data_Type;
      end record;

end Leander.Data_Types.Builder;
