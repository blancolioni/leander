with Ada.Containers.Vectors;

package Leander.Errors is

   --  Everything Leander reports about a program comes here: Report for
   --  anything with a source position or none, and Note_Error for a
   --  failure already described some other way. Either one makes
   --  Had_Errors true.
   --
   --  While a handle operation runs, it collects what is reported, each
   --  diagnostic once, for Leander.Diagnostics (#194); it also writes
   --  each to standard error if the handle echoes them. Outside one, a
   --  report is written to standard error.

   procedure Report
     (File_Name  : String;
      Line       : Natural;
      Column     : Natural;
      Message    : String;
      Is_Warning : Boolean := False);
   --  Report "file:line:column: message". A zero Line or Column is left
   --  out, and so is an empty File_Name. A warning is written with
   --  "warning: " in front and is not counted as an error.

   procedure Note_Error;
   procedure Clear;
   function Had_Errors return Boolean;

   function Error_Count return Natural;
   --  How many errors have been reported or noted so far, by anything;
   --  Clear leaves it alone. Whether it changes is whether something
   --  failed in between.

   function Image (Item : Leander.Diagnostic) return String;
   --  As Report writes it: the file's simple name, line and column.

   package Diagnostic_Vectors is
     new Ada.Containers.Vectors (Positive, Leander.Diagnostic);

   procedure Start_Collecting (Echo : Boolean);
   --  Collect what is reported from now on, writing it to standard error
   --  too if Echo. Collections nest: only the outermost starts afresh,
   --  and its Echo holds for the inner ones.

   function Stop_Collecting return Boolean;
   --  End the innermost collection, and return whether it was the
   --  outermost, whose diagnostics Collected then returns.

   function Collected return Diagnostic_Vectors.Vector;

end Leander.Errors;
