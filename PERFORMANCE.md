# Performance and trade-offs

free-alacarte is a free monad: an effect program is a tree of functor layers
built on the heap and interpreted afterwards.  That is what makes the library
useful — the same program can be run in `IO` with `exec`, interpreted purely
with `foldFree` or `interpret`, or kept as data to inspect — and it is also
what costs time and memory compared with direct code.  This document records
what the benchmark measures, the numbers, and the trade-offs behind them.

## Running the benchmark

`maak bench` builds and runs `benchmark/Bench.hs`; `stack bench` is the same
without Maak.  The benchmark takes optional arguments for the number of steps
and repetitions:

```
stack bench --benchmark-arguments "500000 5"
```

It measures a counter effect: a program of N increments followed by a read,
compared with the same work written directly as a strict pure loop and as an
`IORef` loop.  The benchmark runs each case five times and reports the smallest
time; allocations are read from the RTS statistics (`-with-rtsopts=-T`).

## Results

Measured on an AMD Ryzen 5 7640U (x86_64-linux), GHC 9.10.3, Stack
`lts-24.72`, with N = 500000 and 5 repetitions (timings vary by a few percent
between runs; this is one representative run):

| case | minimum time | allocated |
| --- | --- | --- |
| `direct pure` | 0.109 ms | 0.0 MB |
| `foldFree pure` | 76.617 ms | 148.7 MB |
| `direct IO` | 0.586 ms | 8.0 MB |
| `exec IO` | 8.979 ms | 122.4 MB |

The free representation is hundreds of times slower than the direct strict loop
in this microbenchmark, and the IO interpreter about 15 times slower than the
direct `IORef` loop.  That sounds alarming until the absolute numbers are read:
the direct loop is under a millisecond, and the free versions take tens of
milliseconds for half a million effect steps.  A real program of a few dozen
effects pays microseconds, which is nothing next to the effects it performs (a
database or file access, or even a log line).

## Where the cost comes from

- **The program is data.**  Every step allocates an `Impure` node and a layer
  of the effect functor; the tree is then traversed by the interpreter.  The
  direct loop never leaves the CPU's registers.
- **`foldFree` allocates during the fold.**  Each layer is interpreted by
  `impure (fmap go layer)`, which allocates the closures the algebra consumes.
  `exec` and `interpret` are specialisations of `foldFree` and inherit the
  cost.
- **Coproduct dispatch is per layer.**  `Exec (f :+: g)` and `(:<:)` resolve
  the side of the stack with a pattern match on `Left'`/`Right'`; `INLINEABLE`
  lets GHC inline the small injections and instances in downstream code, but
  the dispatch is still a function call or a case.
- **`send` and `liftF` are cheap.**  They are small constructors and inline
  into tree construction; the convenience does not add a run-time pass.

## A quadratic pitfall we found and fixed

`replicateM_` is defined in terms of `(*>)`.  The default definition of `(*>)`
in `Applicative` is `liftA2 (flip const)`, which for `Free` maps over the whole
right-hand program at every step; building N steps with `replicateM_` was
therefore quadratic in time and allocation.  Before `(*>)` and `(<*)` were
written as structural recursion in the `Applicative` instance (release
1.2.0.0), the benchmark reported:

| N | `foldFree pure` |
| --- | --- |
| 1000 | 8.544 ms, 69.6 MB |
| 2000 | 36.699 ms, 340.0 MB |

After the fix the same program at N = 1000 takes 0.146 ms and allocates almost
nothing; at N = 500000 it is the 76.617 ms / 148.7 MB in the table above.
`(*>) = (>>)` and `(<*)` are the two instances to check first when a
free-monad program grows unexpectedly slow.

## When the free monad is worth it

Use free-alacarte when the separation buys you something:

- several interpreters for the same program — `exec` in production, `interpret`
  into `Either`/`Maybe`/a state monad in tests, a logger that collects lines
  instead of printing them;
- commands, repositories, validation and other domain effects whose handlers
  you want to compose, reuse and test without `IO`;
- keeping the program as data so a handler can inspect, replay or transform it;
- effect stacks small enough that clarity matters more than the last factor of
  raw speed.

Reach for direct `IO`, `ST`, `mtl`/`transformers`, or a hand-written loop when
the program is a tight numeric loop or performs millions of trivial steps per
call.  If a hot path needs a free monad's flexibility and performance, measure
it with `maak bench`, keep the effect stack shallow, and consider inlining the
interpreter for that stack.

## Other trade-offs

- **`foldFree` and very deep programs.**  The fold is ordinary structural
  recursion; a strict algebra over millions of layers in a single program can
  use stack proportional to its depth.  Sequence batches of effects in a
  `do`-block when a single program grows that large.
- **Strictness in the interpreter.**  A pure interpreter whose result is a
  function (as in the benchmark's counter) stays lazy and allocates closures as
  it goes; a strict result record or strict fields can be cheaper if the
  benchmark shows it.
- **Coproduct depth.**  A member at depth d in a `:+:` nest is found by d
  recursive `:<:` steps at compile time and d tag dispatch steps per layer at
  run time.  Keep stacks shallow; the compiler erases the type-level search.
- **`Free` versus a bespoke AST.**  A hand-written GADT or ADT for one program
  is smaller and faster than a generic free monad.  The free monad is the price
  of sharing the interpreter machinery and composing arbitrary effect functors
  through `:+:` and `:<:`.
- **Template Haskell has no run-time cost.**  `Free.AlaCarte.TH` splices exactly
  the `send`-based smart constructors and the `case`-dispatch `execAlgebra`
  you would write by hand; the cost is compile time and the extra
  `template-haskell` boot library in the helper module, not run time.

## Template Haskell trade-offs

`Free.AlaCarte.TH` does not add an interpreter or a dispatch step: a generated
smart constructor is a single `send` call, and a generated `execAlgebra` is the
same constructor `case` a hand-written `Exec` instance uses, with each branch
calling the handler from the `deriveExec` table.  Both are alpha-equivalent to
hand-written code.  The numbers in the table above therefore apply equally to
generated and hand-written smart constructors and `Exec` instances; choosing
the generators does not change the speed or allocation of a program.

The costs are paid while compiling instead:

- **Compile time.**  Each splice calls `reify` on the effect declaration, walks
  its constructors and builds `SigD`/`FunD` declarations (or an `InstanceD`
  and its `case` matches for `deriveExec`).  The work is small per effect type
  but it happens on every build of the module containing the splice;
  `-ddump-splices` makes the generated code visible when a mistake needs
  debugging.
- **A build dependency.**  `Free.AlaCarte.TH` imports `template-haskell`, a GHC
  boot library, so the package declares it as a dependency under the `th` flag
  (enabled by default, bounded to the supported GHC releases).  The core
  `Free.AlaCarte` module still depends only on `base`; modules that never
  import the helper run no splices, and disabling `th` removes the helper
  module and the `template-haskell` dependency entirely.
- **Less explicit source.**  Generated functions and instances do not appear
  in the source file and generated bindings carry no Haddock comment of their
  own.  Their errors point at the splice site, and the supported declaration
  shapes are deliberately limited (see the README and the Haddock for the
  exact shapes and limits).

If a smart constructor needs validation, a different continuation or custom
sugar, write it by hand with `send` or `injectFree`; if an `Exec` instance
needs a class constraint on an effect parameter or non-standard dispatch, write
the instance by hand.  The generated versions are the plain, fastest case.  The
README has the full explanation of what the generators produce, how they work
and their limits.

*Numbers are from one machine and one compiler; run `maak bench` on yours
before making a performance decision.*
