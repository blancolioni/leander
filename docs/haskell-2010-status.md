# Haskell 2010 Feature Status

Status of Haskell 2010 language support in Leander. Legend:

- ✅ **Full** — works end to end
- 🟡 **Partial** — parses/works with real limits (noted)
- ❌ **None** — absent, or parses but fails downstream

Status reflects *end-to-end* behaviour: a form that the parser accepts but the
core rejects is marked by its effective (worst) status.

Last checked against `f17c29c` (2026-10-09), by running each form through
`leander -e` / `leander --main`.

---

## Lexical

| Feature | Status | Note |
|---|---|---|
| Integer literals | ✅ | Decimal, hex (`0x1F`) and octal (`0o17`). Overloaded: `Num a => a`, compiled as `fromInteger n`, or the plain constant at `Int`. |
| Floating literals | 🟡 | Lexed per the Report (`1.5`, `2e3`, `2.5E-1`; `[1..5]` is a range), and correct to the last digit of a `Double`. Always a `Double`, not `Fractional a => a`, so `1.5 :: Rational` fails to type-check: `fromRational` would go through a `Ratio Int` until #86. |
| Char literals | ✅ | Latin-1 only. On Windows, `leander -e "'a'"` loses the quotes before leander sees them (GNAT's runtime strips a leading quote pair from an argument); the same literal in a source file is fine. |
| String literals | ✅ | Latin-1 only. |
| Escape sequences | ✅ | All of Report 2.6: `\a \b \f \n \r \t \v \\ \" \'`, ASCII control names (`\SOH`, longest match), `\^A`, `\65`/`\x41`/`\o101`, and in strings `\&` and gaps, including gaps across lines. A code above 255 is rejected. |
| Negative literals | ✅ | `-1` is prefix negation (see Expressions). Written on a literal, it is a negative literal, so `f (-1) = ...` and a case alternative `-1 -> ...` are negative literal patterns (section 3.17; #205). |
| Layout / offside rule | ✅ | The Report's algorithm (section 10.3; #191): the lexical layer inserts the implied braces and semicolons as the parser reads, after `let`, `where`, `do` and `of` and around a module's body. parse-error(t) is approximated: an implicit block closes at a token that cannot continue it, which covers `let … in` on one line, a block closed by `)`, `,` or `then`, and the like, but not a token that could continue the block yet fails later. |
| Explicit braces / semicolons | ✅ | |
| Line comments `--` | ✅ | Per the Report, `-->` and the like are operators, not comments. |
| Block comments `{- -}` | ✅ | Nested. Pragmas (`{-# … #-}`) are skipped as comments. |
| User-defined operators | ✅ | |
| Fixity (`infix`/`infixl`/`infixr`) | ✅ | Prec 0–9, shunting-yard. An undeclared operator is `infixl 9`; `(:)` is built in as `infixr 5`. The Prelude declares the Report's fixities. |

## Expressions

| Feature | Status | Note |
|---|---|---|
| Lambda | ✅ | Any number of atomic patterns: `\x y -> e`, `\(a,b) -> e`, `\(Just x) _ -> e`. Patterns may nest. |
| Application | ✅ | |
| Operator sections | 🟡 | Right sections `(op e)`, backtick sections `` (`div` 2) `` and bare `(op)` work. **Left sections `(e op)` fail to parse.** |
| Unary negation | ✅ | `- e` is `negate e`, at the precedence of infix `-`: `- 2 * 3` is `negate (2 * 3)`. After an operator of precedence 6 or more it needs parentheses (`a * (- b)`), as section 10.6 has it. `(- e)` is a negation, not a section; the right section is `(subtract e)` (#205). |
| `let` / `where` | ✅ | Both work on bindings, including recursive local functions, and `where` on a case alternative, where it scopes over the alternative's guards and sees its pattern's variables (section 3.13; #187). |
| `if`/`then`/`else` | ✅ | |
| `case` | 🟡 | Works, guards included. No `where` on alternatives. |
| `do` notation | ✅ | Monad-generic desugar, including `let`. A bind of a pattern that can fail calls `fail` when the value doesn't match, as in base: `MonadFail` is its own class, with instances for lists, `Maybe` and `IO`, rather than a method of `Monad` as in the Report. A pattern that cannot fail, such as a tuple, needs no `MonadFail` instance (#180). |
| Tuples | ✅ | Types, constructors and patterns up to size 15, including `(,,)` written alone. |
| List literals | ✅ | |
| List comprehensions | ❌ | No generator/guard syntax. |
| Arithmetic sequences `[a..]`,`[a..b]`,`[a,b..c]` | ✅ | Via `enumFrom*`, on `Int`, `Char`, and any `Enum` instance that relies on the class defaults. `['a' ..]` never ends: the default `enumFrom` counts up through `Int` past code 255. |
## Patterns

| Feature | Status | Note |
|---|---|---|
| Variable / wildcard `_` | ✅ | |
| Constructor patterns | ✅ | |
| Cons / list patterns `(x:xs)` | ✅ | |
| Literal patterns | 🟡 | Integer literal patterns at any `Num` type, matched with `==` against `fromInteger n` (by the primitive at `Int`). Char literal patterns are matched by the primitive, and a string literal pattern is its list of characters, matched one at a time like any nested pattern (#190). Float literal patterns fail with "undefined constructor: Double". |
| Nested patterns | ✅ | To any depth, in function equations, `case` and lambdas: `Just (x:_)`, `x:y:rest`, `[a,b]`, `(Just x, y)`, `Just 0`. The core still takes only variables as constructor arguments, so each equation with a nested pattern is matched one pattern at a time, an inner pattern being matched against a fresh variable once the outer match has bound it. |
| Multiple equations | ✅ | Tried top to bottom, each falling through to the next when any of its patterns fails, including in a later column. Equations that can be told apart by their first column alone are dispatched in one step. |
| Infix definitions | ✅ | `x <+> y = …`, operator or backticked name, with a whole pattern either side (`Just x <|> _`), and the Report's `( funlhs ) apat` form, `(f <+> g) x = …` (#132). |
| Pattern bindings | ✅ | `(a, b) = e` in `let`, `where` and at top level, lazily: `e` is matched only when one of the variables is used, and then as a whole (#112). No guards on a pattern binding. |
| As-patterns `@` | ❌ | `a@(Just x)` raises "invalid pattern". |
| Irrefutable / lazy `~` | ❌ | `~` parses as an unbound variable. |
| Guards (function & case) | 🟡 | Boolean guards with `,` conjunction, fall-through to the next equation, and `where` over guards all work. Pattern guards and `let` in guards ❌. |
| Exhaustiveness / redundancy checks | ❌ | No static check. An unmatched value is a run-time error that names where the match failed, e.g. `f.hs:3:7: Non-exhaustive patterns in f`. |

## Data types

| Feature | Status | Note |
|---|---|---|
| `data`, multiple constructors, args | ✅ | At most 10 arguments per constructor. An 11th overflows a fixed array in `leander-parser-declarations.adb`. |
| Type parameters (polymorphic data) | ✅ | |
| `newtype` | ✅ | Compiles to its field with no wrapper; patterns bind the value itself. |
| Type synonyms (`type`) | ✅ | Parameterised aliases expand in `To_Core`. A synonym is a type name of its module, imported and exported like one (#164). |
| Record syntax (fields, selectors, update) | ✅ | As in Haskell 2010 sections 3.15, 3.17.1 and 4.2.1 (#33): labelled declarations, for `newtype` too, selector functions, construction `C { f = e }` (a field left out is an error if used), update `e { f = e' }` (which may change the type), patterns `C { f = p }` and `C {}`, and record forms of derived `Show` and `Read`. `T(..)` exports and imports a type's labels. Labels may be written qualified, but an update through a qualified-only import fails, because qualified constructor patterns do (#176). Strictness flags are accepted and ignored. |
| Strictness annotations `!` | ❌ | `data P = P !Int` fails with "expected an atomic expression". |
| Infix / operator constructors in `data` | ✅ | `a :+ b` and ``a `C` b``, either side with a strictness flag, and an operator declared prefix as `(:+) a b` (section 4.2.1; #249). A derived `Show` and `Read` write and read a constructor as it was declared, at its operator's precedence (section 11.4), which is the fixity declared before the `data` declaration. |

## Deriving

| Feature | Status | Note |
|---|---|---|
| `deriving Eq` | ✅ | Nullary + parameterized; structural generator. |
| `deriving (Ord, Show, Enum, Bounded, Read)` | ✅ | As in Haskell 2010 chapter 11 (#54, #154). `Ord` compares constructors in declaration order, then fields left to right. `Show` parenthesises a constructor with fields above precedence 10, or a record at precedence 11 and above. `Enum` needs an enumeration, and `Bounded` an enumeration or a single constructor; anything else is reported. `Read` reads what `Show` writes, with the parentheses optional at precedence 10 or less. |
| `deriving Ix` | ❌ | Rejected with "cannot derive …". There is no `Ix` class. |

## Type system

| Feature | Status | Note |
|---|---|---|
| Hindley-Milner inference | ✅ | Robinson unification, occurs check, Algorithm-W. |
| Let-polymorphism / generalization | ✅ | |
| Binding-group dependency analysis | 🟡 | Inference consumes pre-grouped SCCs from an upstream builder. |
| Type signatures (top-level) | 🟡 | A type constructor a signature names must be in scope, though it may be declared later (#142). Used to seed inference, and a plain mismatch (`f :: Int -> Bool; f x = x`) is rejected. But the **inferred-vs-declared generality check is discarded**: `f :: a -> a; f x = x + 1` loads, and so does the Prelude's own `last`, whose body returns `[x]` against `[a] -> a`. |
| Expression annotations `e :: T` | ✅ | Wherever an expression may be, below every operator, with or without a context (section 3.16; #196). `e :: t` is `let { v :: t; v = e } in v`, so the signature is checked as a declared binding's is: one more general than `e`, or with too weak a context, is reported. |
| Polymorphic recursion | 🟡 | Only for signature-annotated bindings. |
| Monomorphism restriction | ❌ | Implicit bindings always generalized. |
| Type defaulting (numeric) | 🟡 | The Report's rules (section 4.3.4), trying `Int` then `Double`: `Int` stands in for the Report's `Integer` until #86. A `default` declaration replaces the list for its own module (#85), and not for an expression evaluated in it. |
| Ambiguity detection | ✅ | A constraint nothing can satisfy is reported against the binding that needs it, whether or not type variables are left: `Show (a -> b)` from `show map`, `Num Bool` from `1 + True` (#76). So is an ambiguous type variable that defaulting cannot resolve, such as `Ord a` alone in `compare (Right 2) (Right 1)`, or `Read a, Show a` in `show (read s)` (section 4.3.4; #158). |
| Higher-rank types | ❌ | (Correctly — not H2010.) |

## Type classes

| Feature | Status | Note |
|---|---|---|
| `class` decls, method sigs | ✅ | A method may have a context of its own, `floor :: Integral b => a -> b` (#247). |
| Default methods | ✅ | A default may use a superclass of the method's own context, as `floor`'s uses `Ord` from `Integral` (#192). |
| Superclasses | ✅ | Transitive closure. |
| `instance` decls | ✅ | |
| Instance contexts `instance C a => C [a]` | ✅ | With or without parentheses around a single predicate (#215). An instance head may be a function type, `instance C b => C (a -> b)`. |
| Partly applied heads `Either e`, `((,) a)`, `((->) r)` | ✅ | `(,)`, `(,,)`, … and `(->)` can be written as prefix type constructors, in a head or a signature (#84). The Prelude uses them for `Functor`/`Applicative`/`Monad` on `Either e` and `((->) r)`, and `Functor` on `((,) a)`, as `base` does. |
| Context propagation / constrained fns | ✅ | |
| Context reduction / simplification | ✅ | HNF + superclass redundancy removal. |
| Dictionary passing | ✅ | No class trace at runtime. |
| Instance with no `where` | ✅ | `instance Foo Bool` takes every method from the class's defaults (#189). |
| Overlapping / flexible instances | ❌ | First head match wins; no overlap check (not H2010). |
| Multi-parameter type classes | ❌ | Single class variable (not H2010 base). |

## Kinds

| Feature | Status | Note |
|---|---|---|
| `* -> *` constructors (`[]`, `(->)`, `(,)`) | ✅ | Written alone as `[]`, `(->)` and `(,)`, as well as applied (#84). |
| Higher-kinded tyvars (`Functor f`) | 🟡 | Work when a scheme supplies the kind; default var kind is `*`. |
| Kind inference / checking | 🟡 | Arity-assigned, not unified; no kind mismatch rejection, no kind variables. |

## Modules

| Feature | Status | Note |
|---|---|---|
| `module Name where` header | ✅ | Dotted names. The header names the module; the file base name must match its last component. |
| Export lists | ✅ | `name`, `(op)`, `T(..)`, `T(C1,C2)`, `C(..)`, `C(m1,m2)`. A name kept back is unreachable even qualified. Types and values are separate namespaces, so `T` alone exports no constructor `T` (#140). `module M` re-export rejected. |
| `import` declarations | ✅ | Resolved by name: `Data.List` is `Data/List.hs` under the importing file's directory, then each `-i` directory, then the installed module directory. Cycles are reported. |
| Qualified / `hiding` / `as` / import lists | 🟡 | All enforced, including `T(..)` and `C(..)` expansion. A type named alone imports no constructor of its name; `hiding` it hides both (#144). Qualified operators work infix (`a M.+ b`, ``a `M.div` b``) as well as in a section (`(M.+)`), with their own fixities (#165). A fixity belongs to its operator and comes only with it, so `hiding` an operator leaves its fixity out too, and a synonym is imported like any type name (#164). |
| Multiple modules / separate compilation | 🟡 | Several modules load and link together, and each one's values are bound under their canonical names, so two modules may declare the same name and a module may declare a Prelude name (#166). Same-named types and instances still collide (#219), and an ambiguous bare name is not reported (#218). A host can supply a module's text instead of a file (#280). `--precompile` writes a `.skix` for any module, and a module is built from its image while the image matches its source and its imports. An image imports what it uses of other modules by name rather than copying it (#167). |
| Library modules | 🟡 | Installed beside the Prelude: `Data.Maybe`, `Data.List`, `Data.Char` (ASCII) and `Control.Monad`, each a part of its report module (#213), the most used part of `Data.Map` (#216), `Data.Monoid` (#215), with `(<>)` as `mappend` and the `Endo`, `All`, `Any`, `Sum`, `Product`, `First` and `Last` newtypes, `Data.Ratio` (#192), and `Data.Bits` on `Int` (#214), with the bitwise primitives `#bitAnd`, `#bitOr`, `#bitXor`, `#shiftL` and `#shiftR`. |
| Auto-imported Prelude | 🟡 | A synthesised `import Prelude`, so it carries an export list like any module. An explicit `import Prelude ...` replaces it (#163). A local declaration shadows an imported name. Code the compiler generates (`do`, comprehensions, `deriving`, `runIO main`) means the Prelude's names whatever is in scope (#222). |

## IO

| Feature | Status | Note |
|---|---|---|
| IO monad (`Int -> IOResult a`) | ✅ | World-passing ADT; an action succeeds with its result or fails with an `IOError`. |
| `do` desugaring for IO | ✅ | |
| `>>=` / `>>` / `return` | ✅ | |
| `putChar`/`putStr`/`putStrLn`/`print` | ✅ | |
| `mapM`/`mapM_`/`sequence`/`sequence_` | ✅ | Monad-generic. |
| Input and files | ✅ | `getChar`, `getLine`, `getContents`, `interact`, `readFile`, `writeFile`, `appendFile`, `readIO`, `readLn` (#89). `getContents`, `interact` and `readFile` are lazy: input is read as it is used. End of input and a missing or forbidden file are `IOError`s. No `System.IO` handles yet. |
| `main :: IO ()` entry | ✅ | Driver runs `runIO main`. |
| `IOError`/`ioError`/`userError`/`catch` | 🟡 | Haskell 98 Prelude style (#88): `catch` handles `IOError`s, not `error` or a failed match. An uncaught one is a runtime error. Only user errors exist until input primitives can fail. No `System.IO.Error` (`catchIOError`, `isUserError`, `ioeGetErrorString`). |
| `foreign import` | 🟡 | `skit` backend only (internal primitives); not H2010 FFI (`ccall`). |
| `foreign export` | 🟡 | `skit` only, for a host to call ([ADR 0004](adr/0004-foreign-exports-and-host-bindings.md), #278). A host finds them by name and type, and calls them with values, through `Leander.Calls`, or through an Ada package `leander --ada-binding` writes from a specification of type synonyms or from a fixed program ([host bindings](../share/leander/docs/host-bindings.md)). |

## Numeric tower

| Feature | Status | Note |
|---|---|---|
| `Num` | ✅ | Instances for `Int`, `Double` and `Ratio a`. `fromInteger` works, an `Integer` being an `Int` until #86. |
| `Real`, `Integral`, `Fractional`, `RealFrac` | ✅ | As in the Report (#192). `Int` is `Real` and `Integral`; `Ratio a` and `Double` are `Real`, `Fractional` and `RealFrac`. `toInteger` gives an `Integer`, which has no instances until #86, so it is only good for `fromInteger`; `toRational` gives a `Ratio Int`. |
| `Floating` | ✅ | As in the Report, with an instance for `Double` (#85) by the C library's functions: outside its domain, one gives a NaN. |
| `RealFloat` | 🟡 | An instance for `Double` (#85). No `decodeFloat` until #86, because a `Double`'s 53-bit mantissa does not fit an `Int`; so `exponent`, `significand` and `scaleFloat` have no defaults by it. `encodeFloat` and `floatRadix` use an `Integer`, which has no literals yet: `encodeFloat (toInteger 3) 4`. |
| `Int` | ✅ | Machine integer, as wide as Skit's object representation allows: 32 bits in `NaN_Boxed_64`, the default, where `minBound` is `-2147483648`, and 30 in `Tagged_32`. |
| `Integer` (bignum) | ❌ | Not arbitrary precision. It appears only in `fromInteger`'s signature. |
| `Double` | 🟡 | `Eq`, `Ord`, `Show`, `Num`, `Fractional`, `Real`, `RealFrac`, `Floating`, `RealFloat`, `Read` and `Enum` instances (#85), and literal patterns. `read` is correct to the last digit, and reads back what `show` writes. Arithmetic is IEEE: `x/0` is an infinity and `0/0` a NaN, and nothing raises. `truncate`, `round` and the rest wrap past `Int`'s range, and give 0 for an infinity or a NaN. `toRational` gives a `Ratio Int` until #86, so it is the simplest continued fraction that is the same `Double` (`1 % 10` for `0.1`, not its exact value), or the nearest that fits, and an error for a `Double` past `Int`'s range; `realToFrac` goes through it. A host passes and receives one as a `Long_Float`, through `Leander.Calls` or an `--ada-binding` package. An IEEE double in `NaN_Boxed_64`, the default; in `Tagged_32`, a 22-bit mantissa and a single's range. |
| `Float` | ❌ | The type constructor exists, but has no instances. |
| `Rational`, `Data.Ratio` | 🟡 | `Rational` is `Ratio Int` until #86, so a numerator or denominator past `Int`'s range overflows. Comparing two ratios multiplies each numerator by the other's denominator, so it overflows sooner (#192). `Data.Ratio` has `(%)`, `numerator`, `denominator` and `approxRational`. A ratio shows as `3 % 4`. No `Enum` instance. |
| `Word` | ❌ | Absent. |
| Overloaded numeric literals + defaulting | 🟡 | Integer literals are overloaded and default to `Int` (#82), and a `Fractional` type to `Double` (#85), so `1/2` is `0.5`. Floating literals are not overloaded: `1.5` is a `Double`. |
| `div`/`mod`/`quot`/`rem`/`divMod`/`quotRem` | ✅ | `Integral` methods (#192). On `Int`, `div` and `mod` round down, `quot` and `rem` towards zero (#79). |
| `even`/`odd`/`gcd`/`lcm`/`(^)`/`(^^)`/`fromIntegral`/`realToFrac` | ✅ | Over `Integral`, `Fractional` and `Real` as in the Report (#192). |
| `**` | ✅ | A `Floating` method (#85). |

## Prelude coverage

Item-by-item status against the Report's Prelude export list is tracked in [#97](https://github.com/blancolioni/leander/issues/97).

| Area | Status | Note |
|---|---|---|
| List functions | 🟡 | Have: `map filter foldr foldl foldl' foldl1 (++) concat reverse length null head tail last init (!!) take drop takeWhile dropWhile span break iterate repeat replicate cycle zip zipWith and or any all elem notElem lookup sum product maximum minimum`. Also `zip3 zipWith3 unzip unzip3`. Also `concatMap foldr1 splitAt lines words unlines unwords scanl scanl1 scanr scanr1` (#79). `sum` and `product` work at any `Num`. |
| Miscellaneous | 🟡 | Have `id const (.) flip ($) ($!) seq not (&&) (\|\|) otherwise fst snd curry uncurry subtract error`. Also `until`, `asTypeOf` and `(=<<)` (#79), and `subtract` at any `Num`, and `undefined` (#179). |
| `Maybe` | 🟡 | Type, `maybe`, derived `Eq`, `Show`, Functor/Applicative/Monad. `fromMaybe`, `isJust`, `catMaybes`, `mapMaybe` and the rest are in `Data.Maybe` (#213). |
| `Either` | 🟡 | Type, `either`, derived `Eq`, `Ord` and `Show`, `Read`, and Functor/Applicative/Monad (#84). |
| Tuples | 🟡 | `Eq`, `Ord`, `Show`, `Read` and `Bounded` instances up to size 7 (#181); the Report asks for 15. |
| `Eq`/`Ord`/`Enum`/`Bounded` | 🟡 | `Eq`: `Bool`, `Int`, `Double`, `Char`, `()`, `[a]`, plus derived `Ordering`/`Maybe`/`Either`. `Ord`: `Bool`, `Int`, `Double`, `Char`, `()`, tuples and `[a]`, plus derived `Ordering`, `Maybe` and `Either`, with `compare`/`max`/`min` defaults. `Enum`: `Bool`, `Int`, `Double`, `Char`, `()`, and derived `Ordering`. `Bounded`: `Bool`, `Int`, `Char`, `()`, tuples, and derived `Ordering`. |
| `Functor`/`Applicative`/`Monad` | 🟡 | Classes, with instances for `[]`, `Maybe` and `IO`. As in `base` rather than the Report, `Applicative` is `Monad`'s superclass and `return` defaults to `pure`, so a user's monad also needs `Functor` and `Applicative` instances. A constraint provides its superclasses, so a `Monad m =>` function can use `pure` and `<*>`, and an `Ord a =>` one can use `==`. `(<$>)`, `(<$)`, `(*>)` and `(<*)` are functions rather than class methods (#79). No `liftA2`/`fail`. |
| `Show` | ✅ | As in the Report: `showsPrec`, `show` and `showList`, with `ShowS`, `shows`, `showChar`, `showString` and `showParen`. Instances for `Bool`, `Int`, `Double`, `Char` (with the Report's escapes, and strings through `showList`), `[a]`, `()`, `Ordering`, `Maybe`, `Either` and tuples up to size 7, and `deriving Show` (#54). |
| `Read` | 🟡 | As in the Report: `readsPrec` and `readList`, with `ReadS`, `reads`, `read`, `lex` and `readParen` (#90). Instances for `Int`, `Double` (#85), `Char` (with the Report's escapes, and strings through `readList`), `Bool`, `Ordering`, `()`, `[a]`, `Maybe`, `Either` and tuples up to size 7. `deriving Read` too (#154). No `Integer` or `Ratio` instance. |
| `Monoid`/`Foldable`/`Traversable` | ❌ | Absent. |

---

## Suggested next steps

Ordered by leverage — most Haskell programs unblocked per unit effort.

### Tier 0 — bugs found while checking this page

These are wrong answers or crashes in forms that are otherwise supported.

- **`last` returns a singleton list.** `last (x:xs) = if null xs then [x] else …` in `Prelude.hs`; should be `x`. It type-checks only because signature generality isn't enforced (item 8). Tracked in [#83](https://github.com/blancolioni/leander/issues/83).
- **Guarded functions that return different parameters lose their dictionary**, even at `Int` (see Patterns → Guards). [#93](https://github.com/blancolioni/leander/issues/93)
- ~~**`['a' .. 'e']` runs out of memory.**~~ Fixed in [#94](https://github.com/blancolioni/leander/issues/94). Any class default that used its own method was compiled as a call to itself; `Enum`'s `enumFromTo` was the case the Prelude hit.
- ~~**`[1..5]` lexes `1.` as a float.**~~ Fixed by the new lexer ([#99](https://github.com/blancolioni/leander/issues/99)). [#95](https://github.com/blancolioni/leander/issues/95)
- ~~**Char literal lexing.**~~ Fixed in [#96](https://github.com/blancolioni/leander/issues/96). Most of what was reported came from the Windows argument layer; the real faults were an end-of-line crash and missing Haskell escapes.

### Tier 1 — cheap, high-frequency (do first)

1. ~~**Prelude breadth.**~~ Mostly landed: folds, zips, `drop`/`takeWhile`/`dropWhile`/`span`/`break`, `elem`/`lookup`/`(!!)`, `replicate`/`iterate`/`repeat`/`cycle`, `any`/`all`/`and`/`or`, `maximum`/`minimum`, `Either`+`either`. Still missing: `concatMap`, `lines`/`words`/`unlines`/`unwords`, scans, `fromMaybe` and friends, `even`/`odd`, `quot`/`rem`, `(^)`.
2. ~~**Guards** (function equations + case alts).~~ Landed for boolean guards; pattern guards and `let` in guards remain.
3. ~~**`deriving Show`** (then `Ord`).~~ Landed with `Enum` and `Bounded` in #54, and `deriving Read` in #154.

### Tier 2 — foundational

4. ~~**Nested pattern compilation.**~~ Landed: nested patterns are matched against fresh variables, one step at a time (#109).
5. ~~**Type synonyms (`type`)** and **`newtype`.**~~ Both landed, and synonyms are scoped to their modules (#164).
6. ~~**Expression type annotations `e :: T`.**~~ Landed in #196.

### Tier 3 — correctness cliffs (bigger, sequence together)

7. ~~**Floating point** (#85) and **type defaulting**.~~ Landed: `Double` and its classes, literals and `Read`, passing Doubles to and from a host, defaulting to `(Int, Double)`, and the `default` declaration. What is left waits for an unbounded `Integer` (#86): overloaded floating literals (`fromRational`), an exact `toRational`, `decodeFloat`, and defaulting to `Integer`. `Float` has no instances.
8. **Enforce signature generality** (stop discarding the inferred-vs-declared check).

### Tier 4 — breadth when needed

9. ~~**Module imports/exports** (multi-file programs).~~ Landed — see `share/leander/docs/modules.md`. Any module's `.skix` is read back, and imports its imports' values by name (#167).
10. ~~**Input IO** (`getLine`/`getChar`).~~ Landed with lazy `getContents`/`interact` and file IO in #89.
11. ~~**Real layout algorithm** (replace ad-hoc indent checks).~~ Landed in #191.
12. ~~**Char/String literal patterns**~~ (#190), **left sections**, ~~**`where` on case alternatives**~~ (#187), **instances with no `where`** — small polish items.
