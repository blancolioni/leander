# Structured Types in the Lambda Calculus

This document describes how Leander compiles algebraic data types and
pattern matching into untyped lambda calculus, which is then executed on
the SKI combinator machine.

## Constructor encoding

Leander uses a **Scott encoding**: each constructor becomes a projection
function that selects one branch from N arguments, where N is the total
number of constructors in the data type.

### Construction rules

Given a data type with N constructors, where the i-th constructor takes
M_i arguments:

    Con_i x1 .. xM  ==>  \x1...\xM.\$1.\$2...\$N. $i x1 ... xM

Each constructor is a function of (M_i + N) arguments. The first M_i
arguments are the constructor's own fields — these come first because a
constructor is applied to them at construction time (`Cons h t`), same as
any ordinary curried function. The remaining N arguments are
continuations (one per constructor), supplied later by whatever pattern-
matches the value. The body applies the i-th continuation to the field
values.

### Examples

**Bool** (2 constructors, 0 arguments each):

    True   =  \$a.\$b. $a
    False  =  \$a.\$b. $b

**List** (2 constructors: [] with 0 args, (:) with 2 args):

    []     =  \$a.\$b. $a
    (:)    =  \x.\y.\$a.\$b. $b x y

**Unit** (1 constructor, 0 arguments):

    ()     =  \$a. $a

**(,)** (1 constructor, 2 arguments):

    (,)    =  \x.\y.\$a. $a x y

(A 0-argument constructor's continuations are its only parameters, so
`True`/`False`/`[]`/`()` look the same regardless of field/continuation
order; `(:)` and `(,)` are where the order actually matters.)

The encoding is built in `leander-data_types-builder.adb`, procedure
`Build`. Variable names are generated as `$a`, `$b`, ... for the
constructor-selection (continuation) parameters, and as further letters
continuing that same sequence for the field parameters.

## Records

Field labels (Haskell 2010, section 3.15; #33) are a front-end matter: each
constructor's labels are kept with its data type, in field order, and
everything written with them becomes positional before it reaches the core
IR. Nothing about a record survives to the calculus.

- A **selector** is an ordinary top-level function, one equation for each
  constructor that has the field, plus one that raises
  `No match in record selector f` when some constructor does not. They are
  added once the module's declarations are all in, so a binding of the same
  name anywhere in the module is reported as a clash.
- **Construction** `C { f2 = e2, f1 = e1 }` is `C e1 e2`, with
  `error "Missing field in record construction f"` for a field left out.
- **Update** `e { f = v }` is `let u (C x1 .. xn) = C x1 .. v .. xn; ...
  in u e`, an equation for each constructor having every field named, and
  a final `No match in record update` one when some constructor does not.
  The helper is monomorphic, so an update may change the type of a field
  whose type is a parameter.
- A **record pattern** `C { f = p }` is `C _ .. p .. _`.

Construction, update and patterns are syntax nodes that keep the module's
environment and ask it about labels only when they are made core, by which
time every data type in the module is declared — a type may be used with
labels above its declaration. The labels are part of a data type's `.skix`
encoding, written after the constructors so that an older image still
decodes, with none.

## Strictness flags

A field may carry a strictness flag, positionally (`data P = P !Int Int`)
or in a record (`{ focus :: !a }`). The flag is accepted and, for now,
ignored: the constructor is as lazy in that field as in any other, so
`P undefined 1` is not bottom (#188). Making it strict, as Haskell 2010
section 4.2.1 asks, is #201. A newtype's field cannot be strict (section
4.2.3), and saying so is reported.

## Pattern matching compilation

Pattern matching on constructors is compiled by the alts compiler
(`leander-core-alts-compiler.adb`) into **constructor application**.
Because a constructed value *is* its projection function, matching is
simply applying the value to one continuation per constructor branch.

### Constructor patterns

For a case expression over a type with N constructors:

    \$v. $v branch_1 branch_2 ... branch_N

Each `branch_i` is a lambda abstracting over the i-th constructor's
field variables, with the body being the corresponding case arm:

    branch_i = \x1.\x2...\xM. expr_i

When a constructor is missing from the case expression and a default
clause exists, the default expression fills that slot instead.

If there is no pattern and no default, the slot raises a run-time
error naming where the match failed, and the function when it has a
name of its own: `f.hs:3:7: Non-exhaustive patterns in f`. The message
reaches the machine a character at a time, as
`#errorRaise (#errorChar c_n (... (#errorChar c_1 0)))`. A string
cannot cross the primitive interface once it has been evaluated, but
each character is an evaluated `Int` (see `Alts.Compiler.Raise_Error`).
Prelude's `error` uses the same two primitives, and the error reaches
the caller as `Leander.Runtime_Error`.

### Example: length

    length []     = 0
    length (_:xs) = 1 + length xs

Compiles to:

    length = Y (\length. \$v. $v 0 (\_.\xs. + 1 (length xs)))

The value `$v` is applied to two continuations:
- First (for `[]`): returns 0
- Second (for `:`): takes head (ignored) and tail `xs`, returns `1 + length xs`

The `Y` combinator provides recursion by binding `length` in its own
definition.

### Example: not

    not True  = False
    not False = True

Compiles to:

    not = \$v. $v False True

The Bool value selects between its two continuations directly.

### Integer patterns

Integer matching uses a different strategy (compare mode) since integers
are primitive values, not Scott-encoded constructors. The compiler emits
a chain of equality tests using the `#eq` primitive:

    case n of
      1 -> e1
      2 -> e2
      _ -> e3

Compiles to:

    \$v. (#eq $v 1 e1) ((#eq $v 2 e2) (e3))

### Default/variable patterns

A variable or wildcard pattern becomes a lambda that captures the
scrutinee:

    case x of
      []  -> e1
      xs  -> e2

The default `xs -> e2` compiles as `\xs. e2`, placed in each
constructor slot that lacks an explicit pattern.

### As-patterns

An as-pattern `x@p` (Haskell 2010, section 3.17) never reaches the alts
compiler. The parser reads `x@apat` as an atomic expression that is only
valid as a pattern. An equation with one is staged
(`Syntax.Bindings.Guards.Lower`), as one with a nested pattern is: each
parameter, or nested argument, is already in a variable `v` when it is
matched, so `x@p` against `v` binds `x = v` around the right-hand side,
and matches `v` against `p`. A pattern binding such as
`whole@(first:_) = e` binds `whole` as it binds the pattern's other
variables.

## Built-in data types

The prelude environment (`leander-environment-prelude.adb`) defines
the primitive structured types before any Haskell source is loaded:

| Type    | Constructors         | Notes                      |
|---------|----------------------|----------------------------|
| `()`    | `()`                 | 1 constructor, 0 fields    |
| `Bool`  | `True`, `False`      | 2 constructors, 0 fields   |
| `[a]`   | `[]`, `:`            | 2 constructors; `:` has 2  |
| `(a,b)` | `(,)`                | 1 constructor, 2 fields    |

Additional data types defined in Haskell source (via `data`
declarations) are processed by `Data_Types.Builder` through the same
encoding.

## From lambda calculus to SKI machine

The `Compile` procedure in `leander-calculus.adb` translates the lambda
calculus tree to SKI machine instructions:

- **Lambda nodes** push a `Lambda` primitive, then the bound variable
  object and the compiled body, followed by two `Apply` operations to
  build a closure.
- **Apply nodes** compile left and right subtrees, then execute `Apply`.
- **Reference nodes** are resolved by first checking the lambda binding
  stack (local variables), then the skit environment (global bindings),
  and finally the Leander calculus environment (which triggers recursive
  compilation on first access).
- **Number nodes** push integer objects directly.

Installing a term resolves every global name it refers to first. So a
global that is not installed yet is linked together with everything
it reaches that isn't installed either (`Handles.Link`):
- the names are split into strongly connected components by their
  references;
- each component is installed once everything it refers to is;
- a single name is installed on its own;
- a component of several names, or a name that refers to itself, is
  installed as one tuple tied with `Y`, and each name is bound to its
  own field.

Without this, two globals that refer to each other would each wait for
the other forever. Instance dictionaries do this routinely: an
`Applicative` instance whose `<*>` uses the `Monad` instance, whose
`return` is that `Applicative`'s `pure` (issue #130).

At runtime, constructed values are chains of `Application_Object` cells
in the SKI machine's heap. Matching a constructor value means reducing
the application of a projection function to its continuation arguments,
which the SKI machine handles through normal combinator reduction.
