package Leander.Run is

   --  What the leander command does, without its command line: the host
   --  driver (Leander.Driver) reads its options and calls these, and a
   --  program that gets its arguments some other way, such as the leander
   --  command on Rose, calls them too. Neither sets an exit status: each
   --  says whether it succeeded, and the caller decides.

   function Evaluate
     (Expression : String;
      Core_Size  : Natural)
      return Boolean;
   --  Evaluate Expression with a core of Core_Size cells, and write its
   --  value to standard output, unless the value is the unit "I". False
   --  if Expression doesn't compile, which has been reported, or if
   --  evaluating it failed, which is written to standard error.

   function Run_Main
     (Path      : String;
      Core_Size : Natural;
      Report    : Boolean := False)
      return Boolean;
   --  Load the module in the file at Path with a core of Core_Size cells,
   --  and run its main. With Report, time the evaluation and write the
   --  machine's statistics afterwards. False if the module doesn't compile, which has been
   --  reported, in which case main isn't run, or if running it failed,
   --  which is written to standard error.
   --
   --  With an image cache (Leander.Images.Set_Cache_Directory), the module
   --  and those it imports are built from their images there when they
   --  can be, and the images of those that had to be compiled are written
   --  there before main runs.

end Leander.Run;
