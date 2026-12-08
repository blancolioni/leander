with Leander.Names;
with Skit.Terms;

package Leander.Calculus is

   type Tree is private;

   function Lambda
     (Name : String;
      Expr : Tree)
      return Tree;

   function Lambda
     (Name : Leander.Names.Leander_Name;
      Expr : Tree)
      return Tree;

   function Lambda
     (Index : Natural;
      Expr  : Tree)
      return Tree;

   function Apply
     (Left, Right : Tree)
      return Tree;

   function Number
     (Value : Integer)
      return Tree;

   function Number
     (Value : Long_Float)
      return Tree;

   function Symbol
     (Name : String)
      return Tree;

   function Symbol
     (Name : Leander.Names.Leander_Name)
      return Tree;

   function Symbol
     (Index : Natural)
      return Tree;

   function Compile
     (This     : Tree)
      return Skit.Terms.Term;

   procedure Dispose (This : in out Tree);

   function Has_Reference
     (This : Tree;
      Name : String)
      return Boolean;

   function Free_References
     (This : Tree)
      return Leander.Names.Name_Array;
   --  The names This refers to without binding them, each once.

   function Rename_Free
     (This   : Tree;
      Rename : not null access function (Name : String) return String)
      return Tree;
   --  This with each name it refers to without binding it replaced by
   --  Rename of that name.  Subtrees with nothing renamed are shared with
   --  This rather than copied.

   function To_String (This : Tree) return String;

private

   type Node_Record;

   type Tree is access Node_Record;

end Leander.Calculus;
