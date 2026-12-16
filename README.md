# Free à la Carte

[![Haskell GHC 9.10](https://raw.githubusercontent.com/jjba23/free-alacarte/trunk/badges/haskell-ghc910.svg)](https://www.haskell.org/ghc/)
[![Hackage](https://img.shields.io/badge/hackage-free--alacarte-blue.svg)](https://hackage.haskell.org/package/free-alacarte)
[![Nix flake](https://raw.githubusercontent.com/jjba23/free-alacarte/trunk/badges/nix-flake.svg)](https://nixos.org/)
[![Maak](https://raw.githubusercontent.com/jjba23/free-alacarte/trunk/badges/maak.svg)](https://github.com/jjba23/maak)
[![MIT license](https://raw.githubusercontent.com/jjba23/free-alacarte/trunk/badges/license-mit.svg)](https://github.com/jjba23/free-alacarte/blob/trunk/LICENSE)


> **Combine functors and make embedded DSLs in Haskell.**
>
> *A more algebraic approach to abstraction of effects and dependency injection*
>
> Free monads based on intuitions from the [Data types a la Carte paper](https://webspace.science.uu.nl/~swier004/publications/2008-jfp.pdf) by Wouter Swierstra.

Read further for the classical teletype and filesystem example, and much more explanation.

- **What it is:** a small Haskell library that turns effect functors into one coproduct, runs the free monad built on it, and can generate the effect smart constructors and `Exec` instances with Template Haskell.
- **Who it is for:** Haskell programmers writing embedded DSLs and small effect systems who want the à la carte idea in a core module they can read in an afternoon.
- **Why you will like it:** the core module depends only on `base`, with an optional `template-haskell` helper that can be disabled with the `th` Cabal flag; the test suite doubles as a runnable example of composing `FileSystem` and `Logger` effects, a CQRS repository stack, a pure configuration interpreter and the generated smart constructors and `Exec` instances.

Tested with GHC 9.10.3, 9.12.3 and 9.14.1.

This is `free-alacarte 1.4.1.0`.  What changed, and what breaks, is in
[CHANGELOG.md](https://github.com/jjba23/free-alacarte/blob/trunk/CHANGELOG.md); [VISION.md](https://github.com/jjba23/free-alacarte/blob/trunk/VISION.md) says where this is going next.

## Installation and documentation

Add the library to your package's `build-depends`:

```cabal
build-depends:
    base >= 4.16 && < 5
  , free-alacarte >= 1.0 && < 2
```

or install it from Hackage:

```bash
cabal install free-alacarte
```

The Template Haskell helper is enabled by default.  To build only the core
`Free.AlaCarte` module and drop the `template-haskell` dependency, disable the
`th` flag:

```bash
cabal build -f -th free-alacarte
stack build --flag free-alacarte:-th
```

- [Hackage package](https://hackage.haskell.org/package/free-alacarte)
- Haddock reference: [Free.AlaCarte](https://hackage.haskell.org/package/free-alacarte/docs/Free-AlaCarte.html) and [Free.AlaCarte.TH](https://hackage.haskell.org/package/free-alacarte/docs/Free-AlaCarte-TH.html)
- [Source, examples and issue tracker on GitHub](https://github.com/jjba23/free-alacarte)
- [Changelog](https://github.com/jjba23/free-alacarte/blob/trunk/CHANGELOG.md), [performance notes](https://github.com/jjba23/free-alacarte/blob/trunk/PERFORMANCE.md) and [vision](https://github.com/jjba23/free-alacarte/blob/trunk/VISION.md)
- The examples in this README compile against GHC 9.10.3, 9.12.3 and 9.14.1.

This project uses [Maak](https://github.com/jjba23/maak) as its automation system.  A few tasks matter:
`maak build` compiles the library, `maak check` compiles the library and the
test suite without running it, and `maak test` builds and runs the suite.
`maak hackage` runs `cabal check`, builds the source distribution
(`dist-newstyle/sdist/free-alacarte-<version>.tar.gz`) and the Haddock
documentation, and `maak bench` runs the benchmark.  `maak agents`
regenerates [AGENTS.md](https://github.com/jjba23/free-alacarte/blob/trunk/AGENTS.md) from the pinned skills and the
practices kept in `maak.scm`, and `maak version-check` fails when the files that
name the version disagree.

If you like my work, please support me by [buying me a cup of coffee ](https://bmc.link/jjbigorra) so I can continue with a lot of motivation.

## Free a la Carte tests
The tests for Free a la Carte are a great place to learn the basics and take inspiration.

Check it out: [test/Free/AlaCarte/Test.hs](https://github.com/jjba23/free-alacarte/blob/trunk/test/Free/AlaCarte/Test.hs) and the
use cases in
[test/Free/AlaCarte/UseCases.hs](https://github.com/jjba23/free-alacarte/blob/trunk/test/Free/AlaCarte/UseCases.hs): CQRS
commands over an in-memory repository with an audit log, and pure configuration
interpretation with `interpret`.  The suite also checks the monad and
`foldFree` laws with QuickCheck and the Template Haskell generators for
multi-parameter, GADT and existential effects and `deriveExec` (28 examples in
total).

## Teletype + Filesystem example

This section gives a brief demonstration of using free monads to model effects.

Four effectful functions are defined, categorized into two separate data types.

```haskell
data Teletype a
  = GetChar (Char -> a)
  | PutChar Char a
  deriving (Functor)

data FileSystem a
  = ReadFile FilePath (String -> a)
  | WriteFile FilePath String a
  deriving (Functor)
```

If you are into it, you can also write the Functor instances by hand, for your free monads, e.g.:

```haskell
instance Functor Teletype where
fmap :: (a -> b) -> Teletype a -> Teletype b
fmap f = \case
  GetChar g   -> GetChar (f . g)
  PutChar c g -> PutChar c (f g)
```

An `exec` function can execute values of these data types using the `Free` free monad. This uses intuitions of category theory to describe imperative sequence of computations as a fold over a functor. **NOTE**: the `exec` function is provided by this library and you don't need to implement it yourself.

```haskell
exec :: Exec f => Free f a -> IO a
exec = foldFree return execAlgebra
```

You should then write the `Exec` instances, in other words, the concrete implementations.
**NOTE**: the typeclass `Exec`, and `Exec (f :+: g)` instance are also provided by this library, and you don't need to implement it yourself.

```haskell
class Functor f => Exec f where
  execAlgebra :: f (IO a) -> IO a

instance (Exec f, Exec g) => Exec (f :+: g) where
  execAlgebra = \case
    Left' e -> execAlgebra e
    Right' e -> execAlgebra e

-- write your own implementations
instance Exec Teletype where
  execAlgebra = \case
    GetChar f    -> Prelude.getChar >>= f
    PutChar c io -> Prelude.putChar c >> io

instance Exec FileSystem where
  execAlgebra (ReadFile path f) = Prelude.readFile path >>= f
  execAlgebra (WriteFile path s f) = Prelude.writeFile path s >> f
```

Then we can define some smart constructors to create our embedded DSL and save us some boilerplate, while adding syntactic sugar.

```haskell
getChar :: (Teletype :<: f) => Free f Char
getChar = send (GetChar id)

putChar :: (Teletype :<: f) => Char -> Free f ()
putChar c = send (PutChar c ())

readFile :: (FileSystem :<: f) => FilePath -> Free f String
readFile path = send (ReadFile path id)

writeFile :: (FileSystem :<: f) => FilePath -> String -> Free f ()
writeFile path s = send (WriteFile path s ())
```

`send` locates the effect with `:<:` and lifts one layer into the free monad
with `Pure` as the continuation, so a smart constructor is one line.  When the
program has a single effect, `liftF` lifts a layer without an injection; when
the layer already carries a continuation program, `injectFree` is the explicit
form.

The `cat` function serves as an example of composition. In the following, I use a more general type than that used in the paper. Here we use `mapM_` instead of `mapM` to discard the resulting list of unit.

```haskell
cat :: (FileSystem :<: f, Teletype :<: f) => FilePath -> Free f ()
cat path = mapM_ putChar =<< readFile path
```

The following example uses the `cat` function to print the content of the README.md file in this directory.

```haskell
main :: IO ()
main = exec @(FileSystem :+: Teletype) $ cat "README.md"
```

The complete version of this example is the test suite's
[Free/AlaCarte/Test.hs](https://github.com/jjba23/free-alacarte/blob/trunk/test/Free/AlaCarte/Test.hs), which adds a
`Logger` effect and composes it with `FileSystem` in a
`FileSystem :+: Logger` stack.

## Interpreting without `IO`: `foldFree`

`exec` is only one fold of a free program: `foldFree` is polymorphic in its
result type, so the same program can be interpreted into a pure value, a test
double or another monad.  (When the interpreter is a natural transformation
`forall x. f x -> m x` into a monad `m`, `interpret` is the shorter form built
on `foldFree`.)  The following effect counts and a pure interpreter threads
its state through the fold (the file needs only the library and `base`):

```haskell
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE LambdaCase #-}

module CounterExample where

import Free.AlaCarte

-- An effect with two operations: read the counter and add to it.
data Counter a
  = ReadCounter (Int -> a)
  | AddCounter Int a
  deriving (Functor)

-- Smart constructors.  The counter is the only effect, so liftF lifts one
-- layer into the free monad without needing a coproduct injection.
readCounter :: Free Counter Int
readCounter = liftF (ReadCounter id)

addCounter :: Int -> Free Counter ()
addCounter n = liftF (AddCounter n ())

counterProgram :: Free Counter Int
counterProgram = do
  addCounter 2
  addCounter 3
  readCounter

-- A pure interpreter: the folded result b is Int -> (Int, a), a function
-- that threads the counter state through the program.
runCounter :: Free Counter a -> (Int, a)
runCounter program = foldFree pure' step program 0
  where
    pure' x s = (s, x)
    step = \case
      ReadCounter next -> \s -> next s s
      AddCounter n next -> \s -> next (s + n)
```

Running `runCounter counterProgram` returns `(5, 5)`: the counter ends at 5
and the program's result is 5.  The same `foldFree` is what `exec` uses with
`pure' = return` and `impure = execAlgebra`; nothing in the fold itself needs
`IO`.

## Generating smart constructors and Exec instances with Template Haskell

A smart constructor for an effect functor is mechanical: its signature carries
the `:<:` constraint and its body is one `send` call.  An `Exec` instance is
also mostly mechanical: one `case` branch per constructor that delegates to a
handler.  `Free.AlaCarte.TH` writes both from the effect declaration for you:

```haskell
{-# LANGUAGE TemplateHaskell #-}

module EffectExample where

import Free.AlaCarte
import Free.AlaCarte.TH

data Logger a = LogLine String a
  deriving (Functor)

deriveSmartConstructors ''Logger

data Repository a
  = FindRecord Int (Either String Int -> a)
  | SaveRecord Int Int a
  deriving (Functor)

deriveSmartConstructorsFor [''Repository]

data Ping a = Ping String a
  deriving (Functor)

deriveSmartConstructorsWith ("my" ++) ''Ping
```

The helper is optional.  The core `Free.AlaCarte` module depends only on
`base`; `Free.AlaCarte.TH` uses `template-haskell`, a GHC boot library, and is
built with the package's `th` flag (enabled by default).  Turning the flag off
builds only `Free.AlaCarte` and drops the `template-haskell` dependency (see
[Installation and documentation](#installation-and-documentation)).  You can
also always write a smart constructor or an `Exec` instance by hand: the
generated code is exactly what you would write, and the rest of this README
shows the hand-written style as well.

### What `deriveSmartConstructors` generates

For the declaration above the splice adds declarations equivalent to these:

```haskell
logLine :: (Logger :<: f) => String -> Free f ()
logLine message = send (LogLine message ())

findRecord :: (Repository :<: f) => Int -> Free f (Either String Int)
findRecord key = send (FindRecord key id)

saveRecord :: (Repository :<: f) => Int -> Int -> Free f ()
saveRecord key value = send (SaveRecord key value ())

myPing :: (Ping :<: f) => String -> Free f ()
myPing message = send (Ping message ())
```

The generated signatures are polymorphic over the effect stack (`f`), exactly
as if the functions had been written by hand with `send`: they work in
`Free Effect`, in `Effect :+: Other` and at any depth of a `:+:` nest.  The
type variable `f` is quantified as a specified variable, so with
`TypeApplications` you can pin the stack at a call site (`logLine @App "hi"`).
For a multi-parameter effect `Effect p a`, the effect parameters are
quantified after `f`, so `lookupKV @f @store` can also be pinned when needed.

The rules that turn a declaration into functions are:

- `deriveSmartConstructors ''Effect` generates one function per constructor.
  The function is named after the constructor with its first letter
  lower-cased (`LogLine` becomes `logLine`).
- `deriveSmartConstructorsFor [''Repository, ''Command]` is the same splice for
  several effect types; it concatenates the declarations for each type.
- `deriveSmartConstructorsWith rename ''Effect` passes the constructor name as
  a `String` to `rename` (for example `("logger" ++)` gives `loggerLogLine`).
  Use it when two effects in one module have constructors with the same name
  and the generated functions would collide.

### Supported declaration shapes

The effect declaration may have one or more type variables; for a
multi-parameter effect the **last** type variable is the effect result and the
preceding variables are effect parameters.  The generated signature quantifies
the parameters and constrains `Effect p :<: f`:

| declaration | generated constructor |
| --- | --- |
| `LogLine String a` (final field is the result variable `a`) | `logLine :: (Logger :<: f) => String -> Free f ()`, body `send (LogLine message ())` |
| `FindRecord Int (Either String Int -> a)` (final field is `r -> a`) | `findRecord :: (Repository :<: f) => Int -> Free f (Either String Int)`, body `send (FindRecord key id)` |
| `data KV store a = LookupKV store String (Maybe String -> a)` | `lookupKV :: (KV store :<: f) => store -> String -> Free f (Maybe String)` |
| a record constructor whose final field is `a` or `r -> a` | fields before the final one become arguments, in declaration order; the final field becomes `()` or `id` |
| a GADT constructor `GadgetAsk :: IORef Int -> (Int -> a) -> Gadget a` | `gadgetAsk :: (Gadget :<: f) => IORef Int -> Free f Int` |
| an existential constructor `forall x. Show x => ExistentialShow x (String -> a)` | `existentialShow :: forall f x. (Existential :<: f, Show x) => x -> Free f String` |

GADT declarations are supported when each constructor returns the effect type
applied to its type variables (`Effect a`, or `Effect p a` for a
multi-parameter effect).  Existential type variables and their constraints
from `ForallC` are added to the generated signature; the generated function
takes those variables as arguments, so the caller chooses them and GHC checks
the constraints just as it would if you wrote the function by hand.

The final field of a smart-constructor constructor decides the shape of the
generated function: `a` becomes `()`, and `r -> a` becomes `id` (and the
operation's result is `r`).

### Generating `Exec` instances with `deriveExec`

`deriveExec` splices an `Exec` instance from the effect declaration and an
explicit table mapping each constructor to its handler function.  The first
argument is the effect functor type quoted as a type (the type constructor for
a single-parameter effect, or the constructor applied to its concrete
parameters for a multi-parameter effect):

```haskell
{-# LANGUAGE TemplateHaskell #-}

module ExecExample where

import Free.AlaCarte
import Free.AlaCarte.TH

data Logger a = LogLine String a
  deriving (Functor)

handleLogLine :: String -> IO r -> IO r
handleLogLine message next = putStrLn message >> next

deriveExec [t| Logger |] [('LogLine, 'handleLogLine)]
```

This generates the equivalent of:

```haskell
instance Exec Logger where
  execAlgebra layer = case layer of
    LogLine arg1 arg2 -> handleLogLine arg1 arg2
```

A handler receives the constructor's fields in declaration order.  At the
point the handler is called the layer is `f (IO r)`, so a final field of type
`a` is an `IO r` continuation and a final field of type `r -> a` is an
`r -> IO r` continuation; the handler performs the effect and returns `IO r`,
usually by running the continuation:

```haskell
handleFindRecord :: Int -> (Either String Int -> IO r) -> IO r
handleFindRecord key next = do
  result <- lookupRecord key
  next result

handleSaveRecord :: Int -> Int -> IO r -> IO r
handleSaveRecord key value next = do
  storeRecord key value
  next

deriveExec
  [t| Repository |]
  [ ('FindRecord, 'handleFindRecord)
  , ('SaveRecord, 'handleSaveRecord)
  ]
```

GADT and existential constructors work the same way; the pattern match in the
generated `execAlgebra` brings existential constraints into scope, so a
handler can have a signature such as `Show x => x -> (String -> IO r) -> IO r`.
Every constructor must have exactly one entry in the mapping and every key must
name a constructor of the declaration; a missing, extra or duplicate entry is a
compile-time error naming the constructor.

The generated instance has no context.  For a multi-parameter effect, applying
the type in the quote to a concrete parameter gives handlers the concrete
field types:

```haskell
type KVHandle = IORef (Map String String)

deriveExec
  [t| KV KVHandle |]
  [ ('LookupKV, 'handleLookupKV)
  , ('StoreKV, 'handleStoreKV)
  ]
```

If handlers need a class constraint on an effect parameter, write the `Exec`
instance by hand; `deriveExec` is a convenience for the common case, not a
replacement for an instance that needs custom context or dispatch.

### How it works

Template Haskell runs the generators at compile time.  A splice calls `reify`
on the quoted type name, which gives the `DataD` or `NewtypeD` declaration and
its constructors.

For a regular declaration with more than one type variable, the last type
variable is the result variable and the preceding ones are effect parameters;
`data KV store a` therefore becomes the functor `KV store` with constraint
`KV store :<: f`.  GADT declarations are inspected through `GadtC` and
`RecGadtC`; their result type is checked to be the effect type applied to type
variables.  Constructors wrapped in `ForallC` contribute their existential
type variables and constraints to the generated signature.

For each smart-constructor constructor the generator:

1. takes every field before the last as a function argument;
2. accepts a last field `a` (a plain result, replaced by `()`) or
   `r -> a` (a continuation, replaced by `id`), where `a` is the effect result
   variable;
3. creates a fresh type variable `f` and the constraint `Effect p :<: f`;
4. builds a `SigD` signature and a `FunD` definition whose body is
   `send (Constructor arguments continuation)`;
5. splices those top-level declarations into the module.

`deriveExec [t| Effect |] handlers` additionally reifies the declaration,
validates the handler table against its constructors, builds an `InstanceD`
for `Exec`, and emits a `FunD 'execAlgebra` whose body is a `case` over the
layer with one constructor pattern per branch calling the mapped handler.

Nothing is interpreted at this stage: the generated smart constructors are the
same `send`-based functions a person writes by hand, and the generated `Exec`
instance is the same `case` dispatch a hand-written one uses.  Run GHC with
`-ddump-splices` to see the exact declarations a splice adds.  A splice must
be at the top level, the effect declaration must be a top-level `data` or
`newtype`, and the module needs `{-# LANGUAGE TemplateHaskell #-}` (plus
`GADTs`/`ExistentialQuantification` if the declaration itself uses them).

### Supported shapes and limits

The generators are deliberately small and fail at compile time rather than
guessing:

- the effect must be a `data` or `newtype` declaration with at least one type
  variable (the last one is the effect result) and at least one constructor;
- constructors must be ordinary, record or GADT constructors (`NormalC`,
  `RecC`, `GadtC`, `RecGadtC`); infix constructors are not supported;
- a GADT constructor's result must be the effect type applied to type
  variables (`Effect a` or `Effect p a`); indexed result types such as
  `Effect Int` are rejected because such a layer is not a functor over the
  result type;
- a smart-constructor constructor's final field must be exactly the effect
  result variable or a continuation `r -> a`; a constructor with no fields or
  with another final type is rejected;
- existential type variables and their constraints are supported, with the
  variables quantified in the generated signature;
- record field names and field strictness (`!`) are ignored by the generated
  smart constructor: fields are passed positionally before the final
  continuation field, so field order in the declaration matters;
- the generated name only lower-cases the first character; use
  `deriveSmartConstructorsWith` for acronyms, prefixes or collisions;
- `deriveExec` requires one `(constructor, handler)` entry per constructor, no
  duplicate or unknown entries, and rejects a constructor with no fields;
  handlers in a generated instance are checked by GHC against the concrete
  effect type in the type quote;
- a phantom effect parameter or existential variable that does not appear in
  the generated function's arguments or result may require
  `AllowAmbiguousTypes` or an explicit `TypeApplications` annotation.

### Trade-offs

- **Run time: none.**  A generated smart constructor is a single `send` call
  and a generated `execAlgebra` is a direct `case` dispatch, identical in
  behaviour and run-time cost to hand-written code.  There is no reflection or
  dispatch added at run time.
- **Compile time and a dependency.**  `Free.AlaCarte.TH` uses
  `template-haskell`, a GHC boot library, and each splice reifies the effect
  and builds a syntax tree while compiling.  That cost is paid when the module
  with the splice is compiled; importing only `Free.AlaCarte` runs no splice.
  The package declares `template-haskell` under the `th` flag; turning the flag
  off removes both the helper module and that dependency while keeping the core
  `base`-only.
- **Less explicit code.**  Generated declarations are not in the source file,
  and their errors are reported at the splice site rather than at a written
  function.  `-ddump-splices` shows the generated declarations when debugging.
  Generated functions also carry no Haddock comment of their own; document the
  naming convention next to the effect declaration.  `deriveExec` keeps the
  handler table in one place, and a missing or renamed constructor is caught at
  compile time.
- **Convenience over custom sugar.**  If a smart constructor needs validation,
  a different name or a different continuation (for example a partial program
  rather than a single layer), write that constructor by hand with `send` or
  `injectFree`.  If an `Exec` instance needs a constraint on an effect
  parameter or non-standard dispatch, write the instance by hand.  The
  generators stop where handwritten code starts to carry meaning.

## Real-world example: CQRS commands and a persistence repository

CQRS keeps the write side -- commands that change a model -- apart from the
reads, and a persistence repository hides the store behind an effect.  Modelled
as functors, the command effect, the repository effect and a logger compose
exactly the way the teletype and filesystem did.  The complete program below
uses the library, its Template Haskell helper and `containers`, and compiles as
written:

```haskell
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}

module CqrsExample where

import Data.IORef
import qualified Data.Map.Strict as Map
import Free.AlaCarte
import Free.AlaCarte.TH

-- The write model ---------------------------------------------------------

newtype UserId = UserId String
  deriving (Eq, Ord, Show)

data User = User
  { userId :: UserId
  , userName :: String
  , userActive :: Bool
  }
  deriving (Eq, Show)

data RepoError
  = UserNotFound UserId
  | UserAlreadyExists UserId
  deriving (Eq, Show)

newtype UserRepo = UserRepo (IORef (Map.Map UserId User))

-- The effects -------------------------------------------------------------

-- CQRS commands: the write side asks for a command to be executed.  Each
-- layer carries the repository handle the handler needs; in a larger
-- program that handle would be a connection pool or a database handle.
data Command a
  = CreateUser UserRepo UserId String (Either RepoError User -> a)
  | RenameUser UserRepo UserId String (Either RepoError () -> a)
  | DeactivateUser UserRepo UserId (Either RepoError () -> a)
  deriving (Functor)

-- Persistence: the repository effect hides the store.
data Repository a
  = FindUser UserRepo UserId (Either RepoError User -> a)
  | SaveUser UserRepo User (Either RepoError () -> a)
  deriving (Functor)

-- Logging: one line of output.
data Logger a = LogLine String a
  deriving (Functor)

-- Smart constructors ------------------------------------------------------

-- Generate logLine, findUser, saveUser, createUser, renameUser and
-- deactivateUser from the effect declarations above.
deriveSmartConstructorsFor [''Command, ''Repository, ''Logger]

-- Interpreters -------------------------------------------------------------

instance Exec Logger where
  execAlgebra (LogLine message next) = putStrLn message >> next

instance Exec Repository where
  execAlgebra = \case
    FindUser (UserRepo store) uid next -> do
      users <- readIORef store
      next $ maybe (Left (UserNotFound uid)) Right (Map.lookup uid users)
    SaveUser (UserRepo store) user next -> do
      modifyIORef' store (Map.insert (userId user) user)
      next (Right ())

-- A command is one handler program over Repository :+: Logger.  The Exec
-- instance for Command nests exec over that smaller stack, so the command
-- side is written in the free monad just like application code.
instance Exec Command where
  execAlgebra = \case
    CreateUser repo uid name next -> exec (handleCreate repo uid name) >>= next
    RenameUser repo uid name next -> exec (handleRename repo uid name) >>= next
    DeactivateUser repo uid next -> exec (handleDeactivate repo uid) >>= next

-- Command handlers ---------------------------------------------------------

handleCreate :: UserRepo -> UserId -> String -> Free (Repository :+: Logger) (Either RepoError User)
handleCreate repo uid name = do
  logLine ("CreateUser " ++ show uid)
  existing <- findUser repo uid
  case existing of
    Right _ -> pure (Left (UserAlreadyExists uid))
    Left (UserNotFound _) -> do
      let user = User uid name True
      _ <- saveUser repo user
      pure (Right user)
    Left err -> pure (Left err)

handleRename :: UserRepo -> UserId -> String -> Free (Repository :+: Logger) (Either RepoError ())
handleRename repo uid newName = do
  logLine ("RenameUser " ++ show uid)
  result <- findUser repo uid
  case result of
    Left err -> pure (Left err)
    Right user -> do
      _ <- saveUser repo (user { userName = newName })
      pure (Right ())

handleDeactivate :: UserRepo -> UserId -> Free (Repository :+: Logger) (Either RepoError ())
handleDeactivate repo uid = do
  logLine ("DeactivateUser " ++ show uid)
  result <- findUser repo uid
  case result of
    Left err -> pure (Left err)
    Right user -> do
      _ <- saveUser repo (user { userActive = False })
      pure (Right ())

-- The application ----------------------------------------------------------

-- The stack is read right-associatively: Command :+: (Repository :+: Logger).
-- The :<: instances find every member at any depth, so the smart
-- constructors do not care where in the nest their effect sits.
type App = Command :+: Repository :+: Logger

app :: UserRepo -> Free App ()
app repo = do
  logLine "provisioning users"
  created <- createUser repo (UserId "alice") "Alice"
  logLine ("createUser: " ++ show created)
  renamed <- renameUser repo (UserId "alice") "Alice Cooper"
  logLine ("renameUser: " ++ show renamed)
  found <- findUser repo (UserId "alice")
  logLine ("findUser: " ++ show found)
  missing <- deactivateUser repo (UserId "bob")
  logLine ("deactivateUser: " ++ show missing)

main :: IO ()
main = do
  repo <- UserRepo <$> newIORef Map.empty
  exec (app repo)
```

The program prints the log lines of the three effects as it runs; the
repository is read back through `findUser` after the rename, and a command for
a user that does not exist reports `UserNotFound` instead of failing:

```
provisioning users
CreateUser UserId "alice"
createUser: Right (User {userId = UserId "alice", userName = "Alice", userActive = True})
RenameUser UserId "alice"
renameUser: Right ()
findUser: Right (User {userId = UserId "alice", userName = "Alice Cooper", userActive = True})
DeactivateUser UserId "bob"
deactivateUser: Left (UserNotFound (UserId "bob"))
```

The command handlers are themselves programs in the free monad: each one is
written as a plain `do`-block over `Repository :+: Logger`, and the `Exec
Command` instance interprets it with a nested `exec`.  That is the point of
composing effects as functors -- an interpreter can use other effects without
the application knowing, and every handler can be tested on its own by
replacing the `Repository` instance or folding it with a pure interpreter.
The smart constructors are generated from the effect declarations by
`deriveSmartConstructorsFor`; each generated function is a one-line `send`
call, and you can still write one by hand when you want custom sugar.  The
hand-written `Exec` instances in this example show the manual style; the
`deriveExec` section above shows how the same instances can be generated from
a handler table.

## Performance and trade-offs

Free monads build an explicit program tree and interpret it, so they trade raw
speed for composability and for several interpreters of the same program.  The
benchmark in `benchmark/Bench.hs` (run with `maak bench`) measures the overhead
for a 500,000-step counter program:

| case          | minimum time | allocated |
| ------------- | ------------ | --------- |
| direct pure   | 0.109 ms     | 0.0 MB    |
| foldFree pure | 76.617 ms    | 148.7 MB  |
| direct IO     | 0.586 ms     | 8.0 MB    |
| exec IO       | 8.979 ms     | 122.4 MB  |

For a few dozen effects the absolute cost is microseconds; for tight loops or
millions of trivial steps direct code is faster.  Note how `Applicative` for
`Free` defines `(*>)` and `(<*)` structurally: the default `(*>) =
liftA2 (flip const)` made `replicateM_` quadratic (N=2000 took 36.7 ms and
340 MB before the fix in 1.2.0.0).  The full analysis, methodology and guidance
are in [PERFORMANCE.md](https://github.com/jjba23/free-alacarte/blob/trunk/PERFORMANCE.md).

## More on the topic

I can only extremely recommend the following resources to gain more understanding about the ideas and intuitions behind this library, and behind Data types à la Carte.

- [Original paper, by Wouter Swierstra](https://webspace.science.uu.nl/~swier004/publications/2008-jfp.pdf)
- [Powerpoint explanation, by Wouter Swierstra](https://webspace.science.uu.nl/~swier004/talks/2018-fp-ams.pdf)
- [Good alternative explanation and implementation, by Travis Cardwell](https://www.extrema.is/blog/2022/04/04/data-types-a-la-carte)

## Projects using Free a la Carte

- [WikiMusic API](https://github.com/jjba23-project-graveyard/legacy-wikimusic-api)
- [WikiMusic SSR](https://github.com/jjba23-project-graveyard/legacy-wikimusic-ssr)
- [Yak](https://github.com/jjba23-project-graveyard/legacy-yak)
- [Rephs](https://github.com/jjba23-project-graveyard/legacy-hsresumebuilder)
- [HSResumeBuilder](https://github.com/jjba23-project-graveyard/legacy-hsresumebuilder)

## Contributing

Read [AI_POLICY.md](https://github.com/jjba23/free-alacarte/blob/trunk/AI_POLICY.md) and [AGENTS.md](https://github.com/jjba23/free-alacarte/blob/trunk/AGENTS.md) before opening a change.  Behaviour changes
start with a test: `maak check` compiles the library and the test suite,
`maak test` builds and runs the suite, and both have to be green before a commit
lands.

## Licence

free-alacarte is free software, licensed under the MIT License.  See
[LICENSE](https://github.com/jjba23/free-alacarte/blob/trunk/LICENSE) for the full text.
