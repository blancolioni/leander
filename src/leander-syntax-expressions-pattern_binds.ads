private package Leander.Syntax.Expressions.Pattern_Binds is

   --  A do block's pattern bind, p <- e; rest, for a p that is not a
   --  variable.  It becomes
   --
   --     let ok p = rest
   --         ok _ = fail "..."
   --     in e >>= ok
   --
   --  with the second equation only when p can fail to match, as base
   --  does: a bind of a pattern that cannot fail, such as a tuple, does not
   --  need MonadFail (#180).  Whether p can fail depends on how many
   --  constructors its types have, which is known only once every data
   --  type in the module has been declared: so it is decided when This is
   --  made core, by asking Env then.

   subtype Parent is Leander.Syntax.Expressions.Instance;
   type Instance is new Parent with private;

   function Pattern_Bind
     (Location : Leander.Source.Source_Location;
      Pattern  : Leander.Syntax.Patterns.Reference;
      Value    : Reference;
      Rest     : Reference;
      Bind     : Reference;
      Fail     : Reference;
      Env      : Leander.Environment.Reference)
      return Reference;

   overriding function To_Core
     (This : Instance)
      return Leander.Core.Expressions.Reference;

private

   type Instance is new Parent with
      record
         Pattern : Leander.Syntax.Patterns.Reference;
         Value   : Reference;
         Rest    : Reference;
         Bind    : Reference;
         Fail    : Reference;
         Env     : Leander.Environment.Reference;
      end record;

   function Allocate
     (This : Instance'Class)
      return Reference
   is (Reference (Syntax.Allocate (This)));

   function Pattern_Bind
     (Location : Leander.Source.Source_Location;
      Pattern  : Leander.Syntax.Patterns.Reference;
      Value    : Reference;
      Rest     : Reference;
      Bind     : Reference;
      Fail     : Reference;
      Env      : Leander.Environment.Reference)
      return Reference
   is (Allocate
         (Instance'
            (Location, Pattern, Value, Rest, Bind, Fail, Env)));

end Leander.Syntax.Expressions.Pattern_Binds;
