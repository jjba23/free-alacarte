# Changelog

Notable changes, newest first.  Releases before 1.0.1.0 were not recorded in
this file; the git history is the record.

## 1.5.0.0 (2026-12-16)

### Added

- `Free.AlaCarte.TH` now supports multi-parameter effects (the last type
  variable is the result and preceding variables are effect parameters),
  GADT constructors (`GadtC`/`RecGadtC`) whose result is the effect type
  applied to its type variables, existential constructors (`ForallC`) with
  their constraints, and record GADT constructors.  Generated smart
  constructors quantify the parameters, existential variables and constraints
  and remain `send`-based and polymorphic over the effect stack.
- `Free.AlaCarte.TH.deriveExec :: Q Type -> [(Name, Name)] -> Q [Dec]`:
  generates an `Exec` instance from an effect type and an explicit table
  mapping every constructor to its handler.  The type quote can apply concrete
  parameters (for example `[t| KV KVHandle |]`), handlers receive the
  constructor fields (including the `IO r` or `r -> IO r` continuation),
  missing/unknown/duplicate constructors fail at compile time, and GADT and
  existential handlers get the existential constraints in scope.
- The package has a `th` Cabal flag (default `True`, manual) that builds the
  optional `Free.AlaCarte.TH` module and its `template-haskell` dependency;
  turning it off builds only `Free.AlaCarte` with `base`.  The test suite is
  marked unbuildable when the flag is off.

### Changed

- The test suite covers a multi-parameter effect with a concrete generated
  `Exec` instance, a GADT effect with an existential constructor, a regular
  ADT with an existential constructor, a multi-parameter GADT with a
  generated `Exec` instance, and a multi-parameter newtype continuation
  (28 examples, all passing).
- `README.md` and the `Free.AlaCarte.TH`/`Free.AlaCarte` Haddock explain the
  expanded supported shapes, `deriveExec` and its handler signatures, the
  `th` flag, and the trade-offs of generated versus hand-written code.
  `VISION.md` and `PERFORMANCE.md` are updated accordingly; issues #1 and #2
  are implemented.

## 1.4.1.0 (2026-12-16)

### Changed

- Documentation only; no API or run-time behaviour changes.  The README's
  Template Haskell section now explains what `Free.AlaCarte.TH` generates, how
  the splice reifies an effect declaration and builds the declarations, which
  declaration shapes are accepted, and the trade-offs and limits of generating
  smart constructors.  The `Free.AlaCarte.TH` and `Free.AlaCarte` Haddock carry
  the same explanation beside the functions, and the package description
  mentions it.  `VISION.md` now names `cabal sdist` in `maak hackage`.
- `PERFORMANCE.md` records the Template Haskell trade-offs: generated smart
  constructors are the same `send` calls as hand-written ones with no run-time
  cost, while compilation pays the reification cost and the helper module
  depends on the `template-haskell` boot library.
- GitHub issues record the documented next steps: extended generator shapes
  ([#1](https://github.com/jjba23/free-alacarte/issues/1)), `deriveExec`
  ([#2](https://github.com/jjba23/free-alacarte/issues/2)), a runnable
  teletype example ([#3](https://github.com/jjba23/free-alacarte/issues/3)), a
  benchmark baseline ([#4](https://github.com/jjba23/free-alacarte/issues/4))
  and doctest-style examples
  ([#5](https://github.com/jjba23/free-alacarte/issues/5)).

## 1.4.0.0 (2026-12-16)

### Changed

- The `free-alacarte` raster illustration images (`resources/img/free-1.webp`
  and `resources/img/free-2.webp`) are removed from the repository, the
  package's `extra-source-files` and the README; the SVG badges stay.
- `README.md` and `CHANGELOG.md` replace the Org-mode files so the Hackage
  package page renders Markdown, and `maak hackage` now runs `cabal check`,
  `cabal sdist` and the Haddock build.  `cabal sdist` produces the Hackage
  tarball.

## 1.3.0.0 (2026-12-16)

### Added

- `Free.AlaCarte.TH`: Template Haskell smart-constructor generation from
  ordinary effect declarations whose final field is `a` or `r -> a`.  The module
  exports `deriveSmartConstructors`, `deriveSmartConstructorsFor` (several
  effects in one splice) and `deriveSmartConstructorsWith` (custom naming); the
  generated functions are the same `send`-based, polymorphic smart constructors
  a person would write.  `template-haskell` (`>= 2.18 && < 2.25`) is added to
  the library and test-suite dependencies; the core `Free.AlaCarte` module keeps
  `base` as its only dependency.
- The README CQRS/repository example and `test/Free/AlaCarte/UseCases.hs` now
  generate their smart constructors with `Free.AlaCarte.TH`;
  `test/Free/AlaCarte/Test.hs` checks the generator on record constructors and
  renamed constructors (23 examples).

### Changed

- `README.md` gains a "Generating smart constructors with Template Haskell"
  section and the CQRS example uses the generator; `VISION.md` describes the
  helper module, its supported shapes and its limits; `PERFORMANCE.md` notes
  that generated constructors have no run-time cost.

## 1.2.0.0 (2026-12-16)

### Added

- `benchmark/Bench.hs` and `maak bench`: a base-only benchmark comparing direct
  pure and `IORef` code with `foldFree` and `exec`; `PERFORMANCE.md` records the
  measurements, methodology, costs and advice.
- `maak hackage` (and `maak haddock`): `cabal check`, `stack sdist` and the
  Haddock build; `hackage` is now part of the release gate, and `cabal-install`
  is in the flake dev shell.
- `test/Free/AlaCarte/UseCases.hs`: real-world use cases for CQRS commands over
  an in-memory repository with an audit log, and pure configuration lookup
  interpreted into `Either`.  `test/Free/AlaCarte/Test.hs` also tests `inj` and
  `prj` directly, runs pure `foldFree` counter and trace interpreters, and checks
  monad/`foldFree`/`inj`/`prj` laws with QuickCheck (21 examples).
- The Cabal metadata is Hackage-ready: `cabal-version: 3.0`, `author`,
  `copyright`, `category`, `bug-reports`, `source-repository head`,
  `extra-doc-files` (including `PERFORMANCE.md`), test resources and benchmarks
  in `extra-source-files`, `autogen-modules`, trimmed default extensions, base
  bounds and dependency bounds.  `cabal check` reports no warnings.

### Fixed

- `Applicative (Free f)` now defines `(*>)` and `(<*)` structurally.  The
  default `(*>) = liftA2 (flip const)` mapped over the whole right-hand program
  at each step, making `replicateM_` and other sequential builders quadratic in
  time and allocation (N = 2000: 36.7 ms / 340 MB before; N = 1000 after:
  0.146 ms / ~0 MB).  `PERFORMANCE.md` has the numbers.

### Changed

- `README.md` updates the Maak task summary and adds a performance and
  trade-offs section linking `PERFORMANCE.md`; `VISION.md` reflects the expanded
  suite and benchmark.

## 1.1.0.0 (2026-12-16)

### Added

- The project follows the conventions of its sibling repositories:
  `AI_POLICY.md`, this changelog, `VISION.md`, the shared badges, an
  `.editorconfig` and `.gitattributes`, and a `.github/` directory holding the
  CI, pull-request and release workflows and the funding file.
- `maak.scm` is a Maak file of the collection's shape: it names its tasks in an
  explicit export list, adds `fmt`, `check`, `clean`, `default`, `agents`,
  `sdist` and the `version`, `version-check`, `sync-version` and `release`
  ritual, and keeps the existing `build`, `test`, `hot-reload`, `hr` and `dev`
  tasks.
- `AGENTS.md` is generated by `maak agents` from the pinned skills and the
  practices kept in `maak.scm`.
- Three combinators that take boilerplate out of programs and handlers:
  `liftF` lifts one layer of a functor into `Free`, `send` does the same after
  the `:<:` injection so a smart constructor is one line, and `interpret` runs
  a program in any `Monad` from a natural transformation.  The suite exercises
  all three, and the README examples use `liftF` and `send`.
- Every exported name in `Free.AlaCarte` carries Haddock documentation, the
  module opens with a guided overview of the coproduct, the `:<:` search, the
  free monad, `foldFree` and a worked example, and the trickier instances and
  equations are commented in place.  The module has an explicit export list and
  Haddock reports 100% coverage.
- `README.md` keeps the teletype and filesystem example and extends it with a
  pure `foldFree` interpreter and a complete CQRS command and persistence
  repository program; both new examples compile and run against the library.
- The library and the README examples build with GHC 9.10.3, 9.12.3 and 9.14.1,
  and `tested-with` in `free-alacarte.cabal` records those three versions.  (At
  the time of writing the latest upstream releases are GHC 9.10.3, 9.12.5 and
  9.14.2, and Stackage's latest LTS, `lts-24.72`, pins GHC 9.10.3.)

### Changed

- Relicensed from the GNU Lesser General Public License, version 3 or later, to
  the MIT License, matching the other projects in the collection.  `LICENSE`
  replaces `COPYING`, and every source file carries the short SPDX header the
  collection uses.
- `free-alacarte`'s README adopts the collection header, badges, version
  statement and links to the vision and the changelog.
- `maak release` is the collection's release ritual (the version copies, the
  notes, the gate, the commit, the tag, the push and the release on the forge);
  the source distribution the old `release` task built is now `maak sdist`.
- The Stack resolver moved from `lts-24.3` to `lts-24.72`, the latest Stackage
  LTS, which still pins GHC 9.10.3; the suite passes on it.

## 1.0.1.0 (2026-03-03)

### Added

- A Nix flake (`flake.nix`, `flake.lock`) providing the development shell, and
  a Stack configuration that builds inside it (`stack.yaml` with `nix:
  enable: true`, `hie.yaml` for the editor).

### Changed

- The version moved from 1.0.0.9 to 1.0.1.0.
