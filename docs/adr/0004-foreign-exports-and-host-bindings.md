# ADR 0004: Foreign Exports and Host Bindings

- **Status:** Proposed
- **Date:** 2026-12-13
- **Deciders:** Fraser Wilson
- **Issue:** #278 (apply a prepared function without compiling text)
- **Related:** #279 (memory kept per evaluation), #281 (unit results for
  bound functions), #282 (lists across the foreign boundary), #194
  (failures as values), blancolioni/rose#1505 (Leander for trellis's
  scripts)

## Context

A host calls Haskell today only by writing the call as text and passing it
to `Evaluate` or `Try_Evaluate`, for example
`runLayout "tall" 50 1 0 24 1024 744 3`. Each call is parsed, its types are
inferred, and it is compiled and installed before it runs. That is right
for a REPL, and wrong for a host that calls the same function on every
event.

Rose's trellis is such a host: it would call a user's layout on every
change to the screen and a key handler on every chord. Measured on Rose
under QEMU (blancolioni/rose#1505), with Skit at -O2:

| per event                                 | layout  | key    |
|-------------------------------------------|---------|--------|
| one `Try_Evaluate` per event              | ~50 ms  | ~30 ms |
| the same work, 300 events in one call     | ≤3 ms   | ~7 ms  |

Nearly all of each call goes on compiling it. Each compile also takes terms
from `Skit.Terms` and cells that the handle keeps (#279).

Leander already has the parts a direct call needs. `Handles.Resolve` gives
the machine's object for a compiled top-level name, linking it on first
use, and `Skit.Handles` can push it, push arguments, apply and evaluate.
`Receive_Value` and `Send_Value` turn integers, booleans and strings into
objects and back.

What it lacks is safety. Compiling the text type-checked every call. A
host that applies a name's object to objects of its own choosing has no
such check: an `Int` where the function expects a list, or a function
whose type needs a class dictionary, runs as nonsense rather than failing.
A direct call is safe only if the function's type and the arguments' types
are both known and agree.

## Decision drivers

- **Check once, not per call.** A type check belongs where it can fail
  usefully: when the program is loaded, or when the host looks a function
  up. A call should do no more than build its arguments, apply, evaluate
  and read the result.
- **The script is not known when the host is built.** A host such as
  trellis loads a user's script at run time, and the user can replace it.
  Whatever is generated for the host can depend only on what the host
  expects, never on a particular script.
- **The script says what is callable.** A host should reach only what the
  program offers it, at a type the program states, not any top-level name
  at whatever type inference gave it.
- **Every failure is a value** (#194). A call that fails, runs out of steps
  or out of memory comes back as an `Outcome`, and the handle can be used
  again.
- **One evaluation per call.** The step limit and the minimum free space
  bound a whole call, so the result is complete when the evaluation ends.
  Nothing the host reads afterwards runs more of the program.

## Decision

### 1. `foreign export`

A module offers a function to its host with a foreign export declaration,
the counterpart of `foreign import`:

```haskell
foreign export skit "tall" tallLayout
  :: Int -> Int -> Int -> Int -> Int -> [(Int, Int, Int, Int, Int)]
```

- **The name** (`"tall"`) is what the host looks up. It is unique among
  the exports of the handle's module and the modules it imports; a second
  export of the same name is an error when the module is loaded.
- **The entity** (`tallLayout`) is a top-level value of the module.
- **The type is monomorphic,** with no type variables and no context.
  The entity is checked against it as against a type signature, so a
  polymorphic or class-constrained entity can be exported at an instance
  of its type: `sum :: Num a => [a] -> a` exported at `[Int] -> Int`. Its
  dictionaries are applied when the export is compiled, so none reaches
  the host.
- **The type may be a synonym,** such as `Layout` from the host's binding
  specification (section 5). This is how a script states its export's type
  without writing it out again: it is checked once its synonyms are
  expanded.
- **The types a host can exchange** are `Int`, `Double`, `Bool`, `Char`,
  `String`, `()`, lists and tuples of these, and, as a result only, `IO`
  of these.
  An export's type is a function of such types, or one of them. Other
  types, such as a module's own data types or functions as arguments, are
  rejected: a host could neither build nor read them.

### 2. Compiled exports force their results

Each export compiles to a binding of its own, which applies the entity to
its arguments and forces the whole result before returning it: a list's
spine and every element, each field of a tuple, every character of a
string. The forcing is generated from the export's type, with `seq`.

An export whose result is `IO t` is run as `runIO` runs a program, and its
result of type `t` is then forced in the same way.

So one evaluation does the whole call, within the handle's step limit, and
the host reads the result from the machine without evaluating anything
more.

### 3. Exports are kept with the module

The environment records each export: its name, the binding it compiled to,
and its type. A module's image carries the same in its annotations, so a
module built from its cached image offers the same exports. The image
format's version changes with it.

### 4. `Leander.Calls`

A new public package lets a host find and call exports:

- **`Find (Handle, Name, Expected) return Export`.** `Expected` is a type,
  written as in Haskell. `Find` fails if there is no export of that name,
  or its type is not `Expected`. Types are compared after expanding
  synonyms and normalising them, which is exact for monomorphic types.
- **`Export_Names (Handle, Expected)`** lists the exports of a type, for a
  host that offers whatever the script provides, such as every layout.
- **Values** are a host-side tree: integer, boolean, character, string,
  unit, list of values, tuple of values.
- **`Try_Call (Handle, Export, Arguments) return Call_Outcome`.** The
  arguments are checked against the export's type, structurally, which
  costs little next to an evaluation. They are built into the machine,
  applied to the export's binding, and evaluated once. The result is read
  back into a value tree. A failure is returned as `Try_Evaluate` returns
  it, with the same `Failure_Kind`. `Call` raises instead, as `Evaluate`
  does.

No call parses, infers or compiles anything, and none installs a term.

### 5. Generated host bindings

`leander --ada-binding` reads a **binding specification** and writes an Ada
package of typed subprograms over `Leander.Calls`.

A specification is an ordinary Haskell module of type synonyms. Each
synonym for a function type or an action names a *kind* of export the
host calls, not a particular export. The other synonyms, such as `Place`,
only help write them, and a tuple or a list type that one of them names is
written in Ada under its name:

```haskell
module Trellis.Host where

type Place  = (Int, Int, Int, Int, Int)
type Layout = Int -> Int -> Int -> Int -> Int -> [Place]
type OnKey  = Int -> Int -> IO ()
```

The host installs the specification where its scripts' imports find it,
and a script names its exports' types with it:

```haskell
import Trellis.Host

foreign export skit "spiral" spiral :: Layout
foreign export skit "keys"   keys   :: OnKey
```

The type is then written once, in the specification:

- **The generator** reads it when the host is built, before any script
  exists.
- **A script** imports it, and the compiler checks the script's exports
  against it.
- **`Find`** checks a loaded script's export against the same type. This
  is the check that matters when the script is someone else's: a script
  that writes an export's type out in full, wrongly for its host, is
  consistent with itself, and only the host's own copy of the type catches
  it, when the script is loaded rather than when it is called.

For each kind the package has a private type for a found export of that
type, a `Find` that takes the export's name, a list of the names that have
that type, and a `Call` that takes and returns Ada types. A tuple becomes
a record, and a list an array or a vector:

```ada
type Place is record
   F1, F2, F3, F4, F5 : Integer;
end record;
type Place_Array is array (Positive range <>) of Place;

type Layout is private;
function Find_Layout (H : Leander.Handle'Class; Name : String) return Layout;
function Layout_Names (H : Leander.Handle'Class) return Name_Array;
function Call
  (H : Leander.Handle'Class; F : Layout;
   A1, A2, A3, A4, A5 : Integer)
   return Place_Array;
```

So an export is found by its name, which the script chooses, and checked
by its type, which the host declares: a user can add a layout called
`spiral`, and trellis finds it with `Find_Layout (H, "spiral")`. The Ada
compiler checks the host's side of every call, `Find` checks the script's
side once, and nothing is checked per call that can't already be known.

The generated package uses only `Leander.Calls`, so a host can also write
a binding by hand, or use `Leander.Calls` directly. The generator writes
what has a plain Ada type: a list of lists, a list of `()`, and a list or a
tuple in a tuple are left to `Leander.Calls`, until a host needs them
(share/leander/docs/host-bindings.md).

**A script known when the host is built** can be the specification
itself. For a host that builds in a fixed program, which nobody replaces,
`--ada-binding` also reads a module's `foreign export` declarations, and
writes one kind for each export, named after it. `Find` still checks the
loaded program against them, so a host that loads a changed program
finds out when it is loaded.

## Options considered

### A. Keep calls as text

No change to Leander. Rejected: it costs a compile per call, which is
measured above, and it keeps every call's memory (#279).

### B. Prepare any top-level name, checked when it is prepared

`Prepare (Handle, "runLayout")` would look a name up, check its inferred
type, and return something to apply. This needs no new syntax. Rejected:
any name becomes callable, not only what the program offers; a
polymorphic or constrained name needs a type chosen and its dictionaries
supplied at run time, which is the compiler's job; and nothing forces the
result, so reading it runs more of the program outside the step limit.

### C. A raw push-and-apply API only

Expose `Push`, `Apply` and `Evaluate` on objects, and let hosts build and
read values themselves. Rejected as the host's interface: nothing stops a
host applying a function to the wrong objects, and every host would write
the same conversions. `Leander.Calls` uses these operations inside.

### D. Generate the Ada binding only from the script

Read the script's exports, and write an Ada package for them, with no
specification. Rejected as the only way: a host such as trellis is built
before the user's script exists, and the script can be replaced while the
host runs, so it can only be built against what it expects. Kept for a
host whose program is fixed when it is built (section 5).

### E. A specification of signatures, apart from the scripts

The specification would hold type signatures, read but not compiled, and
each script would write its exports' types out in full. Rejected: every type was written twice, once by the host and again by
each script, and only `Find` noticed when they differed. Synonyms in an
importable module say the same once, and let the compiler check a script
against them.

## Consequences

- **#282 is answered by section 4:** lists and tuples cross the boundary
  as value trees, in both directions, for exports. Bound foreign functions
  (`Bind`) keep their scalar types until a later decision.
- **#279 is relieved for hosts that call exports:** a call allocates its
  arguments and its result, and installs no term. Whether a handle's
  memory then stays bounded is measured when this is implemented, not
  assumed.
- **#281 stays separate:** this ADR lets a host call Haskell actions. A
  Haskell action that calls the host is #281.
- **The image format changes,** so cached images are rebuilt once.
- **`leander` gains `--ada-binding`.** A host that uses it runs it when
  it is built, from a specification it keeps with its own sources and
  installs for its scripts to import.
- **The set of exchangeable types is small,** and widening it (records,
  `Maybe`, a module's own data types) needs a later decision on how the
  host builds and reads them.

## Implementation

1. Parse `foreign export`, check the entity against its type, and record
   the export in the environment.
2. Compile each export to a binding that forces its result (section 2),
   with `runIO` for an `IO` result.
3. Carry exports in module images.
4. `Leander.Calls`: `Find`, `Export_Names`, value trees, `Call` and
   `Try_Call`.
5. `leander --ada-binding` and its generated packages.
6. Tests at each step, and a measurement against
   blancolioni/rose#1505's figures once steps 1 to 4 are done.

Steps 1 to 4 are usable without step 5, through `Leander.Calls`.
