# Host bindings

A host program calls a Haskell program's `foreign export`s through
`Leander.Calls` (ADR 0004, section 4), or through an Ada package that
`leander --ada-binding` writes for it (section 5). This page is about the
package.

## Running it

```
leander --ada-binding=PATH [--package=NAME] [--output=DIR] [-i DIR ...]
```

- `PATH` is the module to bind. Its imports are found as `--main` finds
  them: beside it, and in each `-i` directory.
- `NAME` is the package written. By default it is the module's name with
  its dots as underscores, and `_Binding` after it, so `Trellis.Host` is
  bound to `Trellis_Host_Binding`. It is not a child unit, which would need
  an Ada parent named after the module.
- `DIR` is where the spec and the body are written, under GNAT's file
  names (`trellis_host_binding.ads` and `.adb`). It is made if it is
  missing. By default it is the current directory.

`leander` exits with a failure, and a message on standard error, if the
module does not compile, or has a kind the generator can't write.

## Kinds

A module's *kinds* are what a host calls:

- **A binding specification:** each of the module's own type synonyms for
  a function type or an action is a kind, named after the synonym. A host
  keeps the specification with its sources, generates its binding when it
  is built, and installs the specification where its scripts' imports find
  it. A script names its exports' types by the synonyms, so the compiler
  checks them.
- **A fixed program:** each of the module's own `foreign export`s is a
  kind, named after the export, with the first letter of each word in upper
  case. Its `Find` takes the export's name by default.

A module may have both. The module's other type synonyms help: a tuple or
a list type that one of them names is written in Ada under that name.

```haskell
module Trellis.Host where

type Place  = (Int, Int, Int, Int, Int)
type Layout = Int -> Int -> Int -> Int -> Int -> [Place]
type OnKey  = Int -> Int -> IO ()
```

For each kind the package has:

- a private type, for an export of that type that has been found;
- `Find_<Kind> (Handle, Name)`, which finds the export `Name` of the
  handle's program, checks its type, and raises
  `Leander.Calls.Export_Error` if there is no such export of this type;
- `<Kind>_Names (Handle)`, the names of the program's exports of this type;
- `Call (Handle, Item, A1 .. An)`, overloaded on the kind's type: a
  function, or a procedure when the result is `()` or `IO ()`. It raises as
  `Leander.Calls.Call` does.

```ada
Tall   : constant Trellis_Host_Binding.Layout :=
  Trellis_Host_Binding.Find_Layout (Handle, "tall");
Places : constant Trellis_Host_Binding.Place_Array :=
  Trellis_Host_Binding.Call (Handle, Tall, 0, 24, 1024, 744, 3);
```

A host that must not fail on a script's error uses `Leander.Calls.Try_Call`
for the export, which `Find` has already checked.

## Types

| Haskell | Argument or result | Field or element |
|---|---|---|
| `Int` | `Integer` | `Integer` |
| `Double` | `Long_Float` | `Long_Float` |
| `Bool` | `Boolean` | `Boolean` |
| `Char` | `Character` | `Character` |
| `String` | `String` | `Ada.Strings.Unbounded.Unbounded_String` |
| a tuple | a record, with fields `F1` .. `Fn` | (not written) |
| a list | an unconstrained array | (not written) |
| `()` | no result | (not written) |

A tuple or a list type is named after the helper synonym for it, if there
is one, and otherwise after the kind: `Layout_Result`, `Layout_Argument_2`.
A list of `Int`, `Double`, `Bool` or `String` is `Integer_Array`,
`Long_Float_Array`, `Boolean_Array` or `String_Array`, and a list of a
record `R` is `R_Array`.

A `Double` result may be an infinity or a NaN, as Haskell's arithmetic
gives them (`1/0`, `0/0`), and a host may pass one. GNAT's validity checks
on floats (`-gnatVf`, which `-gnatVa` includes) treat both as invalid data.
A package that passes Doubles turns those checks off for itself, but a host
compiled with them gets `Constraint_Error` where it uses such a value,
unless it has `pragma Validity_Checks (Off);` there. Where Leander's
machine word is `Tagged_32` rather than the default `NaN_Boxed_64`, a
`Double` is rounded to a 22-bit mantissa on the way in, and one past a
single's range becomes an infinity.

The generator refuses a list of lists, a list of `()`, a tuple with a list
or a tuple in it, and an argument of type `()`, and says to use
`Leander.Calls`, which takes and returns all of them as values.

## What is checked

The Ada compiler checks the host's side of every call. `Find` checks the
script's side once, against the type the package was generated from, when
the export is found. Nothing is checked on each call that can't already be
known.

The packages are compiled in CI with Leander's own warnings and style
checks (`tests/binding`), so a host with strict checks can use them as
they are.
