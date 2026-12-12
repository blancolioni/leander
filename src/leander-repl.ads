package Leander.Repl is

   procedure Start
     (Core_Size : Natural;
      Timing    : Boolean);
   --  Read and evaluate lines until :quit or the end of the input. With
   --  Timing, :report prints how long evaluations and collections took.

end Leander.Repl;
