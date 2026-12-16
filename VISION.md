# Vision

free-alacarte describes effects as functors, composes them into one functor with
the coproduct `:+:` from Wouter Swierstra's *Data types à la carte*, and folds a
program written against that coproduct into an `IO` result through a small
`Exec` class. The library is deliberately small — one module, `base` as its only
dependency — and its future is less about offering a larger effect system than
about making the two ideas it does offer, the coproduct and the fold, worth
trusting and easy to teach.

## Where free-alacarte is today

At version 1.1.0.0 the library is one module, `src/Free/AlaCarte.hs` (about five
hundred lines including its Haddock documentation), MIT licensed, built with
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
  `Applicative` and `Monad` instances that fold through the layers.
- **Smart constructors with `liftF` and `send`.** `liftF` lifts one layer of
  a functor into a free program and `send` does the same with the `:<:`
  injection, so a smart constructor is one line; `injectFree` remains the
  explicit form when the layer already carries a continuation.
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
  `interpret`.

What it does not do is stated as plainly. `exec` is the only runner that
consumes an `Exec` instance and it targets `IO`; `interpret` can run a program
in any other monad, but the library ships no effect-specific handler of its
own. The `:+:` nest is a binary tree and `:<:` searches it; there is no
type-level list of effects and no attempt to make the coproduct behave like an
unordered set. The library has one dependency, `base`, and keeps it that way.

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

- **Direct tests for `inj` and `prj`.** The suite exercises them through the
  smart constructors of a composed effect stack; a test that reads a member
  back out with `prj`, on both sides of `:+:` and with a miss returning
  `Nothing`, is a small missing case.
- **A law test for `foldFree`.** The fold is the unique homomorphism from the
  free monad and its two defining equations are documented in the Haddock; an
  assertion in the suite that `foldFree Pure Impure == id` would pin them.

## New features that would be worth having

- **A `Teletype` example alongside the filesystem one.** The README's prose
  opens with `GetChar`/`PutChar` and `ReadFile`/`WriteFile`; the test suite
  carries only the second pair, so the teletype has a definition in the
  documentation and no run in the tests.
- **One more base-functor combinator** would only be worth it if the coproduct
  cannot express the program on its own; anything that can be written as a
  plain functor does not need a feature here.
- **Doctest-style examples** of the small combinators, so a reader of the
  Haddock sees the type of `inj` and `prj` beside a call that shows them.

## Compared to related projects

| Project | What it is | Where free-alacarte differs |
| --- | --- | --- |
| `free` | The `Free` monad with `foldFree` and many combinators | The building block free-alacarte uses; free-alacarte adds the `:+:` coproduct, `:<:` injection and the `Exec` interpreter on top |
| `mtl` | Interfaces as typeclasses, lifted over a monad stack | Composes concrete effect functors instead of typeclass constraints, so a program names its effects in its result type |
| `extensible-effects`, `fused-effects`, `polysemy` | Larger effect systems built on a type-level list of effects and carriers | A reading-sized subset: Swierstra's binary coproduct, one fold, one `Exec` class |
| `freer-simple` | Freer monads with an extensible union of effects | Shares the idea of composing effects before interpreting them; free-alacarte keeps the functor coproduct and the direct fold |

The others do more than free-alacarte should try to match. They are useful to
read for the shapes a handler can take, and none of them is the reason to grow
this library past what a page of Haddock and one test suite can explain.

## In the long run

- **Small on purpose.** The library is useful because a reader can hold all of
  it in their head and its type errors point at one of three declarations.
- **The example is the documentation.** A program that runs in the test suite
  and reads as an example in the README is worth more than a second API.
- **`base` only.** A dependency would have to buy something the fold cannot
  express, and one page of argument for it.

## Closing

The in-scope items are the cheapest things a contributor can land: a direct
test, a pure interpretation, a law. Anything that changes the public API,
the shape of the coproduct or the licence deserves an argument before a patch.

*This document describes intent, not commitments.*
