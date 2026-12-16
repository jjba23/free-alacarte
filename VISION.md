# Vision

free-alacarte describes effects as functors, composes them into one functor with
the coproduct `:+:` from Wouter Swierstra's *Data types à la carte*, and folds a
program written against that coproduct into an `IO` result through a small
`Exec` class. The library is deliberately small — a core module that depends
only on `base`, plus an optional Template Haskell helper that depends on
`template-haskell` — and its future is less about offering a larger effect
system than about making the two ideas it does offer, the coproduct and the
fold, worth trusting and easy to teach.

## Where free-alacarte is today

At version 1.5.0.0 the library is a core module, `src/Free/AlaCarte.hs` (about
six hundred lines including its Haddock documentation), and an optional
Template Haskell helper, `src/Free/AlaCarte/TH.hs`.  The core depends only on
`base`; the helper on `template-haskell`, a GHC boot library, and the package's
`th` flag (on by default) can disable the helper and that dependency entirely.  It is MIT licensed, built with
Cabal and Stack (`lts-24.72`) inside a Nix flake, and tested with GHC 9.10.3,
9.12.3 and 9.14.1.

What exists and is tested:

- **A coproduct of functors, `f :+: g`.** Two functors side by side, with
  `Left'` holding an `f` and `Right'` holding a `g`, and a derived `Functor`
  instance over the pair.
- **A subtyping relation, `sub :<: sup`.** `inj` lifts a value of a member
  functor into a coproduct and `prj` tries to read one back out; `:<:` is
  reflexive, and the two `:+:` instances find the left and the right member of
  a nest of coproducts. That is what lets a smart constructor of one effect be
  used in a program that carries several.
- **The free monad, `Free f`.** `Pure` holds a value and `Impure` holds one
  layer of the functor around the rest of the program, with `Functor`,
  `Applicative` and `Monad` instances that fold through the layers.  `(*>)`
  and `(<*)` are written structurally, which keeps `replicateM_` linear.
- **Smart constructors with `liftF` and `send`.** `liftF` lifts one layer of
  a functor into a free program and `send` does the same with the `:<:`
  injection, so a smart constructor is one line; `injectFree` remains the
  explicit form when the layer already carries a continuation.
- **Smart constructors and `Exec` instances from Template Haskell.**
  `Free.AlaCarte.TH` exposes `deriveSmartConstructors`,
  `deriveSmartConstructorsFor`, `deriveSmartConstructorsWith` and `deriveExec`.
  The smart-constructor generators handle ordinary, record and GADT
  constructors, existential constructors with their constraints, and
  multi-parameter effects (the last type variable is the result and earlier
  ones are effect parameters); the generated functions are the same
  `send`-based functions a person writes, polymorphic over the effect stack.
  `deriveExec` generates an `Exec` instance from an explicit table mapping
  each constructor to its handler.  The README and the Haddock explain what
  the generators emit, how `reify` drives them, which declaration shapes are
  accepted, and their trade-offs and limits.
- **One fold, `foldFree`, and a runner, `interpret`.** Every interpretation of
  a free program is a value for `Pure` and a way to turn one layer of the
  functor around a result into a result. `interpret` turns a natural
  transformation into a runner for any monad.
- **One effect runner, `exec`.** `foldFree` specialised to `IO`, driven by an
  `Exec` class whose algebra turns a layer of an effect into an `IO` action.
  `Exec (f :+: g)` delegates to whichever side of the coproduct the layer
  belongs to, so a program with several effects is interpreted by writing one
  instance per effect.
- **A suite that is also the example.** `test/Free/AlaCarte/Test.hs` defines a
  `FileSystem` functor and a `Logger` functor, their `Exec` instances, the smart
  constructors they need, and one program that composes both effects through
  `FileSystem :+: Logger`.  It also interprets a `Logger` program purely with
  `interpret`, checks the monad and `foldFree` laws with QuickCheck,
  `test/Free/AlaCarte/UseCases.hs` runs a CQRS command/repository/audit flow
  and pure configuration interpretation with generated smart constructors, and
  the generators themselves are checked on record, renamed, multi-parameter,
  GADT and existential constructors and on generated `Exec` instances
  (28 examples).
- **A benchmark and Hackage packaging.** `benchmark/Bench.hs` (`maak bench`)
  compares direct code, `foldFree` and `exec`, and `PERFORMANCE.md` records the
  numbers and trade-offs.  `maak hackage` runs `cabal check`, `cabal sdist` and
  Haddock; `cabal check` reports no warnings.

What it does not do is stated as plainly. `exec` is the only runner that
consumes an `Exec` instance and it targets `IO`; `interpret` can run a program
in any other monad, but the library ships no effect-specific handler of its
own. The `:+:` nest is a binary tree and `:<:` searches it; there is no
type-level list of effects and no attempt to make the coproduct behave like an
unordered set. `Free.AlaCarte.TH` handles ordinary, record and GADT
constructors, existential constructors with constraints, and multi-parameter
effects, but only when the constructor returns the effect type applied to type
variables; indexed GADT results such as `Effect Int` and infix constructors
are rejected with a compile-time error. Its generated `Exec` instances have no
context: a handler table works when handlers are polymorphic in effect
parameters or the type quote applies them concretely, and an instance whose
handlers need a class constraint on a parameter is written by hand. The core
module has one dependency, `base`, and keeps it that way; `template-haskell`
is confined to the helper module and can be omitted with the `th` flag.

## The vision

1. **The fold is the interface.** `foldFree` is already generic over the result
   type; the vision is that a reader can use it to write a handler this library
   never needed to ship — one into a pure value, one into a test double, one
   into another monad — without adding a class to the library.
2. **One effect, one functor, one instance.** Every effect a program carries is
   a functor and one `Exec` instance, and the coproduct does the composing. A
   feature that needs a second way to combine effects has an argument to make
   first.
3. **A worked example that runs.** The README and the test suite should keep
   showing the same teletype-and-filesystem program, so what the prose says a
   program looks like is what the suite runs.

## Features that are in scope and not built yet

- **A benchmark baseline.** `maak bench` reports numbers on the current machine;
  storing a baseline beside it would make a regression such as the `(*>)`
  quadratic one fail a gate automatically.  Tracked in
  [#4](https://github.com/jjba23/free-alacarte/issues/4).

## New features that would be worth having

- **A `Teletype` example alongside the filesystem one.** The README's prose
  opens with `GetChar`/`PutChar` and `ReadFile`/`WriteFile`; the test suite
  carries only the second pair, so the teletype has a definition in the
  documentation and no run in the tests.  Tracked in
  [#3](https://github.com/jjba23/free-alacarte/issues/3).
- **One more base-functor combinator** would only be worth it if the coproduct
  cannot express the program on its own; anything that can be written as a
  plain functor does not need a feature here.
- **Doctest-style examples** of the small combinators, so a reader of the
  Haddock sees the type of `inj` and `prj` beside a call that shows them.
  Tracked in [#5](https://github.com/jjba23/free-alacarte/issues/5).

## Compared to related projects

| Project | What it is | Where free-alacarte differs |
| --- | --- | --- |
| `free` | The `Free` monad with `foldFree` and many combinators | The building block free-alacarte uses; free-alacarte adds the `:+:` coproduct, `:<:` injection and the `Exec` interpreter on top |
| `mtl` | Interfaces as typeclasses, lifted over a monad stack | Composes concrete effect functors instead of typeclass constraints, so a program names its effects in its result type |
| `extensible-effects`, `fused-effects`, `polysemy` | Larger effect systems built on a type-level list of effects and carriers | A reading-sized subset: Swierstra's binary coproduct, one fold, one `Exec` class |
| `freer-simple` | Freer monads with an extensible union of effects | Shares the idea of composing effects before interpreting them; free-alacarte keeps the functor coproduct and the direct fold |

The others do more than free-alacarte should try to match. They are useful to
read for the shapes a handler can take, and none of them is the reason to grow
this library past what a page of Haddock and one test suite can explain.  All of
them pay the general cost of an explicit program tree described in
`PERFORMANCE.md`; the difference is size and ergonomics, not a free lunch.

## In the long run

- **Small on purpose.** The library is useful because a reader can hold all of
  it in their head and its type errors point at one of three declarations.
- **The example is the documentation.** A program that runs in the test suite
  and reads as an example in the README is worth more than a second API.
- **`base` only in the core.** A dependency there would have to buy something
  the fold cannot express; `template-haskell` stays confined to the opt-in
  helper.

## Closing

The in-scope item is the benchmark baseline.  Anything that changes the public
API, the shape of the coproduct or the licence deserves an argument before a
patch.

*This document describes intent, not commitments.*
