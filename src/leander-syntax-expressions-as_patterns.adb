with Leander.Errors;

package body Leander.Syntax.Expressions.As_Patterns is

   -------------
   -- To_Core --
   -------------

   overriding function To_Core
     (This : Instance)
      return Leander.Core.Expressions.Reference
   is
   begin
      Leander.Errors.Report
        (Leander.Source.Simple_File_Name (This.Location),
         Leander.Source.Line_Number (This.Location),
         Leander.Source.Column_Number (This.Location),
         "an as-pattern is not an expression");
      return This.Inner.To_Core;
   end To_Core;

end Leander.Syntax.Expressions.As_Patterns;
