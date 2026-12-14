# Modules

This document describes how Leander resolves module names, decides what a
module may write, and keeps two modules' declarations apart.

## Overview

A module boundary does two jobs, and Leander keeps them separate on
purpose:

- **Scope** — what the programmer of a module is allowed to *name*. This
  is decided while parsing, by import and export declarations.
- **Linkage** — what a compiled binding can *reach*. This is decided by
  what is in the environment, and is deliberately wider.

Keeping them apart is not a stylistic choice. Compiled code names a type,
constructor or class by its declaring module's own name (`T`). An
importer may hold that name only under another key (`B.T`, after `import
qualified B`), or not at all. So `Con_Data_Type`, `Data_Type`,
`Constructor` and `Get_Class` look in the module's own tables first, and
then follow its imports (`Reaches`, #208), as `Get_Bound_Calculus` does
for values. `Exists` answers from the module's own tables only, which are
its scope. Nothing is ever removed from an environment. A name a module
may not write is one that was never inserted under the name it would
write.

A constructor written qualified in a pattern, as in `f (B.T n)`, arrives
under the key the module holds it under. `Data_Types.Constructor_Index`
matches it by its own name, as record syntax already did.

## Canonical names

A module's own declarations keep their bare names *inside that module*.
They are renamed when another module imports them:

| Written in | Key there | Key in a module that imports it |
|---|---|---|
| `Shapes`: `area` | `area` | `Shapes.area` |
| `Shapes`: `Square` | `Square` | `Shapes.Square` |
| `Prelude`: `map` | `map` | `Prelude.map` |

An importer holds each name under its bare key as well, when the import
makes it visible, so `map` is `map` in every module that does not
declare its own. The Prelude is prefixed like any other module (#166).

Three kinds of name are never prefixed:

- **Built-in syntax**: `[]`, `:`, `()`, `(,)`, `->`, and the reserved
  operators (`..`, `=`, `\`, `|`, `<-`, `@`, `~`, `=>`). The parser
  emits these as literals for every list and tuple form, so they are in
  scope everywhere and no export list mentions them. Real Haskell's
  Prelude does not list them either, for the same reason.
- **Constructor operators**, which start with `:`. A constructor is
  compiled where it is used, never linked by name.
- **Synthetic names**: anything starting `#`, `<` or `$` that is not an
  operator, or `default:`. `Skit.Compiler.Abstract_Variable` matches
  dictionary lambdas *by string*, so binder and reference must stay
  byte-identical.

Renaming at the import boundary rather than at the declaration site is
what avoids a forward-reference problem. At a use site, a top-level name
this module declares, a lambda binding, and the left-hand side of a
declaration are indistinguishable — a binding's left-hand side is parsed
by `Parse_Atomic_Pattern`, which is `Parse_Atomic_Expression` plus
`To_Pattern`. Rewriting names at use sites therefore rewrites binders too.
Since a module's own names never change, the question never arises.

### Link names

Keys say what a module may write. What the machine binds a value under
is its *link name*, and that is always its declaring module's canonical
name: `Shapes.area`, `Prelude.map` (#166). Compiled code refers to a
top-level value by the key written, which is often bare, so every tree a
module hands out goes through `Calculus.Rename_Free` with
`Environment.Link_Name`:

- a name the module declares becomes its own canonical name;
- a bare name an import brought in becomes its origin, the key its
  declaring module's importers hold it under, which `Import` records;
- anything else passes through: a name that is canonical already,
  built-in syntax, and synthetic names.

Only free references are renamed, and a free reference is never a
lambda, `let` or `where` binding, so a local that shadows a top-level
name keeps its meaning. This is the renamer a use site cannot be: by the
time a binding is compiled, its module has been parsed whole.

The renaming is done in two places:

- `Get_Bound_Calculus`, for whatever a module's environment hands out:
  its bindings, and the dictionaries, selectors and defaults elaboration
  stored;
- `Handles.Compile`, for an expression evaluated in a module.

`Get_Bound_Calculus` and `Variable_Binding_Exists` take a module's own
names in canonical form, and route any other module's through the
imports by `Local_Name`. So two modules in one handle each reach their
own `helper`, and a module that declares its own `lookup` reaches the
Prelude's as `Prelude.lookup`. A `.skix` image exports link names, and
loading one types each under its `Local_Name`.

## Import resolution

`Load_Module_By_Name` maps dots to directories, so `Data.List` is
`Data/List.hs`, and searches:

1. the importing file's own directory,
2. each `-i DIR` / `--include=DIR` directory, in the order given,
3. the installed module directory.

A module is named by its own header, not by its file name; the file base
name only has to match the header's last component, and a mismatch is
reported rather than refused. The module cache is keyed by dotted module
name, with a second cache keyed by full path so that loading the same file
twice does not reopen it merely to re-read its header.

The cache is shared by every handle in the process, so a second handle
gets the Prelude without loading it again. A cached module is used only
while it is current (#194):
- its source's record (full name, size and modification time) is the
  one it was loaded from;
- every module it imports is still the cached module of that name, and
  current itself.

Otherwise it is forgotten and loaded again. A module whose load reported
an error isn't cached at all. A handle keeps the environments it loaded,
whatever the cache does afterwards. So a host can load an edited
configuration into a new handle while the old handle keeps running, and
fall back to the old handle if the new one fails.

A module partway through its own parse is recorded, so an import cycle is
a diagnostic instead of an endless recursion.
`Load_Module_By_Name` returns null for both a cycle and a missing module
and reports neither: the useful source location belongs to the import
declaration that asked, so the caller reports.

### Library modules

The installed module directory holds the Prelude and these modules from
the Haskell 2010 report's libraries, written in plain Haskell (#213):

| Module | Exports |
|--------|---------|
| `Data.Maybe` | `Maybe(..)`, `maybe`, `fromMaybe`, `fromJust`, `isJust`, `isNothing`, `catMaybes`, `mapMaybe`, `listToMaybe`, `maybeToList` |
| `Control.Monad` | `Functor(..)`, `Monad(..)`, `MonadFail(..)`, `mapM`, `mapM_`, `sequence`, `sequence_`, `(=<<)`, `when`, `unless`, `forM`, `forM_`, `foldM`, `foldM_`, `replicateM`, `replicateM_`, `zipWithM`, `zipWithM_`, `liftM`, `liftM2` |
| `Data.List` | `sort`, `sortBy`, `insert`, `insertBy`, `nub`, `nubBy`, `delete`, `deleteBy`, `(\\)`, `find`, `partition`, `intersperse`, `intercalate`, `isPrefixOf`, `isSuffixOf` |
| `Data.Char` | `isSpace`, `isAlpha`, `isAlphaNum`, `isDigit`, `isUpper`, `isLower`, `toUpper`, `toLower`, `ord`, `chr` |
| `Data.Bits` | `Bits(..)`: `(.&.)`, `(.|.)`, `xor`, `complement`, `shift`, `shiftL`, `shiftR`, `zeroBits`, `bit`, `setBit`, `clearBit`, `complementBit`, `testBit`, with an `Int` instance |

Each exports only a part of its report module: what the Prelude does not
already have, and what Leander can express. `Data.Char` covers ASCII
only. Re-exports of Prelude names, such as `maybe` and `mapM_`, keep the
Prelude's own definitions.

The Prelude declares `isSpace`, `isAlpha` and `isAlphaNum` for `words`
and `lex`, and withholds them from its export list, because the report
puts them in `Data.Char`. So `Data.Char` declares them itself, and
`Data.Char.isSpace` is bound apart from the Prelude's `isSpace`.

`Data.Map` is not one of the report's libraries, but the part of the
containers package's that programs use most (#216): `Map` with `Eq`,
`Show` and `Functor` instances, `empty`, `singleton`, `fromList`,
`toList`, `insert`, `insertWith`, `delete`, `adjust`, `alter`, `lookup`,
`findWithDefault`, `member`, `size`, `null`, `map`, `filter`, `foldr`,
`foldrWithKey`, `keys`, `elems`, `union`, `unionWith` and `(!)`. It is a
weight-balanced tree, as the package's is. Several of its names are the
Prelude's, so a program imports it qualified, and writes `m M.! k`.

Loading one module partway through another is safe — the lexer keeps its
token state per open file — but `Parse_Context` has a single mutable
environment, so it is saved and restored around each nested load.

### Sources a host supplies

A host can hand Leander a module's text, instead of a file (#280). Rose's
trellis keeps its scripts as leaves of a settings tree, not as files.

```ada
Name : constant String := Handle.Supply (Text, Origin => "scripts/keys");
Diagnostics : constant Leander.Diagnostic_Array :=
  Handle.Load_Supplied (Name);
```

- **`Supply` reads the module's name from its header,** and returns it.
  It returns "" for text with no module header, which supplies nothing.
- **An import finds a supplied module first,** wherever the importer is,
  then searches for a file as above. So a supplied module can stand in for
  a file, or a library module, of the same name. A host supplies every
  module before it loads any, so that they can import each other.
- **Diagnostics name the source by its `Origin`,** with its line and
  column.
- **Supplying a module again replaces its text.** The next load of it, or
  of a module that imports it, compiles it again, and a handle that has
  the old one keeps it, as for a file that has changed (#194). `Withdraw`
  forgets a supplied module, and `Withdraw_All` every one.
- **Supplied sources are the process's,** as loaded modules are, so every
  handle sees them.
- **A supplied module has no image beside it,** since it is in no
  directory, but the image cache keeps its image as it does a file's,
  under the digest of its text. Unchanged text is not compiled again.

`Leander.Sources` keeps the text. A supplied module's path is
`supplied:` and its name as a file name would have it
(`supplied:Layouts/Tall.hs`), and everything that reads a source, or its
size, digest or name, asks `Leander.Sources` with the path, which answers
for a file or for supplied text.

## Module images

`--precompile M.hs` compiles M and writes `M.skix` beside it. That is a
Skit image of M's values, with Leander's annotations carrying what M
declares (`Leander.Images`). None is committed.

An image cache is the other way to get images (rose#1571).
`--image-cache=DIR` with `--main` keeps them in DIR, for a program
whose modules sit where it can't or shouldn't write. `Run_Main` writes the
image of each module it had to compile there before `main` runs
(`Handle.Cache_Images`). An image in the cache is
`DIR/<Module>/<digest>.skix`, the digest being that of the source's
content record in 16 hex digits. So two sources of the same name in
different directories, or a source before and after an edit, have an
image each. The cache keeps the newest 8 images of each module, and
deletes older ones when it writes another. `Load_Module` looks for an
image beside the source first, then in the cache.

`Load_Module` builds a module from its image instead of compiling it if
both of these hold (#167):
- **The source is unchanged.** The image is of meta version 7 and records
  this source with the contents it has now: its full name, its size and a
  64-bit FNV-1a digest of its contents. The time the file was written
  doesn't count, so a copied or checked-out source keeps its image.
- **Its imports are unchanged.** The image's import declarations are made
  as the source would make them. After that, a hash of the source and of
  every module it imports, transitively, must be the one the image
  recorded. So any change to a module below it makes it stale, even one
  that leaves that module's interface alone.

Otherwise the module is compiled from its source, which reports whatever
there is to report.

A module built from its image:
- **Declarations:** it declares the module's data types, classes,
  instances, synonyms, value types, export list and re-exports. It adds
  the fixities and synonyms the module declared to the process's tables,
  each under its key.
- **Bindings:** it has none, and is not elaborated.
- **Caching:** it is cached like any other module.

Its values belong to each handle. A handle reads into its own machine
the images of the modules it loads, directly or through their imports,
once each (`Handles.Read_Images`). The Prelude is loaded the same way,
so a handle created while the Prelude has a current image never
compiles it.

An image holds its own module's values, and imports by name what they
use of other modules' (#167). Skit writes such a value as a named import
when `Dump_Module` says the name is one, which it does when both of
these hold:
- **An import provides it.** A module this one imports provides the
  name wherever the image is read: it exports the name from its own
  image, or has a binding for it to compile. That covers link names such
  as `Prelude.map`, and also synthetic ones such as instance dictionaries
  (`<Eq Int>`) and class defaults (`default:Show:show`).
- **It isn't generated.** A name `Leander.Names.New_Name` made (`_1386`,
  `$group_12`) is numbered by the process that compiled it, and another
  process may number it differently, so it is copied.

Before reading an image, a handle binds everything it imports: the
images of its imports have been read already, and the rest are compiled.
So an image of a module that imports the Prelude holds none of the
Prelude.

`Load_Module (..., From_Source => True)` compiles a module even when it
has a current image. `--precompile` uses it, because `Dump_Module` needs a
compiled module and refuses one built from its image.

## What an import brings in

`Environment.Import` always inserts a module's own exported declarations
under their canonical names, so a qualifier reaches them whatever the
import says. It inserts them under their *bare* names as well only when
the declaration makes them visible:

| Declaration | Bare names inserted |
|---|---|
| `import M` | all of M's exports |
| `import M (a, b)` | `a` and `b` only |
| `import M hiding (a)` | all but `a` |
| `import qualified M` | none |

`T(..)` in an import or export list is expanded once the module is
loaded — only the exporting module can say what it stands for, and what
it stands for depends on what was named: a data type's constructors and
field labels, or a class's methods. A class's methods can also be named
individually, as `Eq((==), (/=))`.

An import list speaks about the same two namespaces as an export list
(#144). `Import` takes its names as two lists, `Types` and `Values`. A
capitalised name standing alone is a type or class. A name written inside
parentheses, or brought in by `(..)`, is a constructor or method. Any
other name is a value. So with `data Pair = Pair Int Int` exported as
`Pair(..)`, `import M (Pair)` brings in the type and leaves the
constructor reachable only as `M.Pair`. `hiding` keeps the Report's one
exception (section 5.3.1): `hiding (Pair)` hides a data constructor
`Pair` as well, since a hiding list could not name it any other way.
`Import_Declaration` remembers which names were written in parentheses
(`Is_Subordinate`), because the parser flattens them into one list.

What the imported module itself imported does not come along (Haskell
2010, section 5.2; #168). It reaches an importer only when the module
re-exports it (see "Re-exports" below). Built-in syntax and synthetic
names, such as instance dictionaries, are the exception: they are in
scope everywhere, so they always pass. A type or class that arrives
only inside an imported scheme is still found by the code that needs
it, through `Reaches` (see the overview).

When an import inserts a bare name for something whose canonical key
differs, it records that key as the bare name's origin (`Origin`). An
unqualified `b` brought in from `B` stands for `B.b`, and a re-export of
`b` passes on that key, not one of its own.

`qualified`, `hiding` and `as` are contextual identifiers, not tokens.
`Leander.Parser.Lexical`'s `Keywords` string is positional against
`First_Keyword`, so adding a keyword silently shifts every later one. Each
is matched on `Tok_Text` and only when what follows it fits — `qualified`
needs a module name after it, `hiding` needs a `(` — which is Haskell's
own rule and leaves a module genuinely called `qualified` working.

## Qualified names

`Scan_Qualified_Name` assembles a maximal run of adjacent components. It
has to consume before it can classify: `A.B.c` is five tokens against
three of usable lookahead, and `At_Constructor` would read only the first
component. Three details matter:

- A dot joins the run only when written tight against a module-shaped
  component either side. That is Haskell's rule, and it is what leaves
  both `f . g` and `f.g` as composition.
- Adjacency is judged on `Tok_Column + Tok_Text'Length`, because
  `Tok_Info.Finish` is set to 1 when a file is opened and never updated
  per token.
- The run is gated on `Tok_Identifier`, never on token text, which keeps
  `[A..B]` safe: `..` lexes as `Tok_Dot_Dot`.

The lexer splits an identifier when the character group changes, so `M.+`
arrives as `M` then `.+` — one token holding the dot and the operator
together. `At_Operator` tests the current token alone, and in `a M.+ b`
that token is `M`. So `At_Qualified_Operator` looks ahead for a module
name followed, with no space, by an operator, as in `M.+` and
`Data.Map.!`, or for a qualified name in backticks, as in `` `M.div` ``
(#165). The infix-expression parser and sections take either kind of
operator. A qualified one is resolved where it is scanned, like any
qualified name, and keeps the fixity its module gave it: `a M.+ b M.* c`
groups as the Prelude's `+` and `*` do. Whether it is a constructor is
decided by the operator after the qualifier (`Operator_Part`), so `M.:+`
is one.

A qualified type name resolves to a key for the visibility check, but what
reaches the type expression is the data type's own id. A `TCon` is
identified by name, and the exporting module built its constructors'
schemes against the unprefixed one, so emitting the key would leave
`Shapes.Shape` refusing to unify with `Shape`.

A type name has to name something in scope (#142). An unqualified one
cannot be checked where it is written, because a signature may name a type
declared further down. So `Parse_Atomic_Type` records the name and its
location with the module's scope (`Scopes.Defer_Type`).
`Check_Deferred_Types` reports each one with "unknown type constructor"
once the declarations are all in, unless it is then one of:
- a type or class in the module's environment, which holds only what its
  imports made visible bare;
- a synonym the module declares, which it may name above its
  declaration;
- a machine primitive (`Core.Types.Is_Primitive_Name`: `Char`, `Int`,
  `Integer`, `Float`, `Double`).

A name qualified by an import needs none of this: `Resolve` has already
checked it against the module it names. Two qualifiers name no import:

- A module may qualify its own names with its own name (Haskell 2010,
  section 5.5.1; #221). Each scope table knows its module's name
  (`Scopes.New_Scope (Self)`), and `Resolve` gives `M.x` inside module
  `M` the bare `x`, which is then checked as the bare name is, deferred
  check included. An import whose alias is also the module's own name
  comes first, for the names it exports.
- The Prelude's qualifier reaches the machine primitives, as in `P.Char`,
  which the Prelude cannot list as exports because no module declares
  them (#224).

An expression evaluated in a loaded module, at the REPL or with `-e`, is
parsed with that module's scope table: each loaded module keeps the one it
was parsed with, and `Enter_Module` sets it on the context. So
`Prelude.foldr` works at the `Prelude>` prompt.

## Export lists

A module with no export list exports everything it declares, which is not
the same as a module with an empty one — `Exports_All` records the
difference. `Is_Exported` settles two cases before consulting any list:

- **never** a `#`-prefixed name, which is an FFI symbol rather than a
  Haskell entity and stays private however the list reads;
- **always** built-in syntax and the synthetic names dictionary passing
  resolves by string.

An export list speaks about two namespaces, kept as two sets
(`Export_Space`): types and classes (`Type_Names`), and values, data
constructors and methods (`Value_Names`). A capitalised name standing alone
in the list is a type or a class, and has to be one: a constructor can be
named only inside its type's parentheses, as `T(C)` or `T(..)` (Haskell
2010, section 5.2). So `data Box = Box Int` exported as `Box` gives an
importer the type and not the constructor (#140). `Import` asks about a
type constructor or class in `Type_Names`, and about a constructor or
value in `Value_Names`. A qualified name asks in the namespace the parser
read it in. The sets, and `Own`, are case-sensitive: `ioError` and
`IOError` are different names. So is every map and set keyed by a name,
module name or file name: each is an `Ada.Containers.Indefinite_Hashed_*`
instance with `Ada.Strings.Hash` and `"="` (#143), rather than the
case-insensitive `WL.String_Maps`.

### Re-exports

An export list can name imported entities, and can name a module
(Haskell 2010, section 5.2; #162, #168):

- **A name** that is in scope bare and that the module did not declare
  is re-exported (`Add_Reexport`). `T(..)` of an imported type exports
  the constructors and labels that are in scope bare; the others are
  left out.
- **`module M`**, where `M` is the name or alias of an import, exports
  every name that `M` exports and that this module holds bare for the
  same entity: its origin is the key `M` exports it under. A name the
  import left out, or one a local declaration shadows, is not
  re-exported. An empty list, `hiding` and `qualified` all show through.
- **`module M`** where `M` is the module's own name exports its own
  declarations.
- **`module M`** where nothing was imported as `M` is reported.

A re-exported name is kept in the export set like any other, together
with the key the module holds it under. An importer gets it under its
bare name, as the import allows, and under its origin. So `A.b`, where
`A` re-exports `b` from `B`, resolves to `B.b` (`Export_Key`), which is
the key the import put it under. `B.b` cannot be written unless `B` is
imported too, because the scope table knows no module `B`.

The list is applied *after* the declarations are parsed: `T(..)` cannot
name its constructors, and an export naming something the module never
declared cannot be spotted, any earlier. By then the parser sits on
`Tok_End_Of_File`, whose column is 0 and outside `Column_Number`, so
`Lexical.Error` raises there — diagnostics of this shape go through
`Leander.Parser.Report` against a location captured when the construct was
written.

The Prelude carries a list of its own, machine-checked by
`Leander.Tests.Modules`: every name it declares that is not `#`-prefixed
and not in an explicit withheld set must be exported, with the missing
ones named in the failure. Adding to the withheld set is how to keep
something back on purpose.

## Deliberate deviations

**`Dump_Module` emits the link surface, not the export list.** An image's
export set is deliberately not filtered through `Is_Exported`. A module
built from its image never has its source opened, so its environment has
`Bindings = null` and no `Values`, and `Skit_Handle.Lookup` — primed from
exactly these names — is the only way anything in the image can be
reached. An export list says what another module may write; it has no
business deciding what the loader can find.

**A fixity belongs to its operator.** The fixity table in
`Leander.Parser.Expressions` is one for the process, but it is keyed by
the operator a declaration is for, such as `Prelude.+` or `M.<+>`, not by
how the operator is written (#164). The parser finds an operator's key
through the scope of the module it parses:
- **Qualified:** the operator the qualifier names.
- **Imported:** the origin the import recorded for the bare name.
- **Otherwise:** the module's own, which has a fixity only if the module
  declares one.

So a fixity comes with its operator wherever an import brings it, and
stays out where none does: `hiding` an operator, or importing a module
qualified only, leaves an operator of that name written bare at
`infixl 9`. Two modules can declare one operator name with different
fixities, because they are two operators. A fixity decoded from an image
goes through `Leander.Parser.Add_Fixity` → `Set_Fixity`, never
`Expressions.Add_Fixity`, which calls `Warning` and raises outside a lexer
session.

**A synonym is a type name.** A module's environment holds its synonyms
with its other type names, and `Environment.Import` passes them on as it
does data types, by the import and export lists: `import Prelude hiding
(String)` leaves `String` out, and `A.Count` names module A's `Count`
(#164). The Prelude exports `String`, `ShowS`, `ReadS` and `FilePath`, as
the Report's does.

The definitions are still in one table for the process,
`Leander.Core.Type_Synonyms`, because expansion happens inside
`Syntax.Types.To_Core`, which has no environment to consult. So the table
is keyed by each synonym's key, such as `Prelude.String`, and the parser
names a synonym in scope by that key (`Environment.Synonym_Key`). Two
modules can declare a synonym of one name, because they are two keys. A
module may use its own synonym above its declaration, where the parser
can't know it yet: `Expand` looks a bare name up among the synonyms of
the module being compiled as well.

**The implicit Prelude import is an ordinary import.** It is a
synthesised `import Prelude` rather than a special case, made after the
module's own imports and only when none of them names `Prelude` (Haskell
2010, section 5.6.1; #163). So `import Prelude hiding (lookup)`,
`import Prelude ()` and `import qualified Prelude as P` say what the
module gets, and the module's declarations are still parsed after every
import. Built-in syntax (`:`, `[]`, `()`, tuples) is in scope whatever
the Prelude import says.

**Generated code names the Prelude.** Syntax the parser expands (`do`,
list comprehensions, enumerations, `if`, guards, `deriving`) and the
driver's `runIO main` refer to the Prelude's names by their canonical
key, `Prelude.>>=`, `Prelude.concatMap`, `Prelude.True` and so on, which
every importer holds whatever its Prelude import says (#222). So a module
that declares its own `>>=`, or imports the Prelude only qualified, still
gets the Prelude's `>>=` in a `do`. Haskell 2010 asks for this.
`runIO` is held this way only: the Prelude withholds it, so no source can
name it, but every importer holds `Prelude.runIO` for the driver (#256).
`Leander.Prelude_Names.Key` makes the key; it is the bare name while the
Prelude itself is compiled, since the Prelude's own names are not yet
prefixed then. The module being compiled is recorded by `Parse_Module`
and by the handle's `Compile` and `Infer_Type`.

## Known limits

- Two types, classes or instances with the same name in two modules are
  still one (#219), and a bare name two imports bring in is not
  reported as ambiguous (#218).
- The scope table keeps one module per alias, the first imported under
  it. So with `import B as M` and `import C as M`, both `M.x` and
  `module M` mean B only.
- The module cache is keyed by module name and shared by the
  process, so the first `Data.List` loaded is the one every later import
  of `Data.List` gets, wherever its file is. A program's own module
  named like a library module can be passed over for the installed one,
  or the other way round. The test fixtures avoid library names for
  this reason.
- An image is stale after any change to a module below it, even one that
  leaves that module's interface alone. Now that images import other
  modules' values by name, a hash of the imports' interfaces would do,
  but the hash is still of their sources.
- When a module's image is stale and one of its imports fails to
  compile, that import's errors can be reported twice: once while the
  image is checked, and once when the module is compiled.

## Key source files

| File | Role |
|------|------|
| `leander-parser.ads/adb` | Module resolution, include paths, the module cache, cycle detection, `Scan_Qualified_Name` |
| `leander-parser-modules.adb` | Export-list and `import` grammar, contextual keywords, applying an export list |
| `leander-syntax-modules.ads/adb` | Builders holding a parsed export list and import declaration |
| `leander-scopes.ads/adb` | Per-module alias table; resolving a qualified name to a canonical one |
| `leander-environment.adb` | `Import` (canonical and bare keys, visibility, export filtering), `Is_Exported`, `Declares`, `Local_Name` |
| `leander-core-type_env.ads/adb` | `Iterate` and `Builder.Insert`, used to lay a restricted import down as a single link |
| `leander-images.ads/adb` | The image's annotation format: the `__leander_meta__` payload (source record, module hash, import declarations, export state, re-exports), reading it, and declaring it in an environment |
| `leander-handles.adb` | The image's export set (`Dump_Module`), and reading images' values into each handle (`Read_Images`) |
| `leander-source_records.ads/adb` | A source's record for the module cache, and its content record and digest for images |
| `leander-prelude_names.ads/adb` | The key generated code uses for a Prelude name, and the module being compiled |
| `leander-errors.ads/adb` | Whether anything has been reported, for tests that assert a module is rejected |
