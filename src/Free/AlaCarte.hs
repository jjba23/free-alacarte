-- free-alacarte --- free monads from the Data types à la Carte coproduct
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -fno-warn-all-missed-specialisations #-}
{-# OPTIONS_GHC -fno-warn-redundant-constraints #-}

-- |
-- Module      : Free.AlaCarte
-- Description : Free monads built from the Data types à la Carte coproduct
-- Copyright   : (c) Josep Bigorra
-- License     : MIT
-- Maintainer  : jjbigorra@gmail.com
--
-- Free monads based on intuitions from the Data types à la Carte paper by
-- Wouter Swierstra
-- (<https://webspace.science.uu.nl/~swier004/publications/2008-jfp.pdf>).
-- Combine functors and make embedded DSLs in Haskell.
--
-- == The idea
--
-- A functor @f@ describes one effect: each constructor is one operation and
-- its last argument is a continuation for the result of that operation.  For
-- example, a filesystem effect is a functor:
--
-- @
-- data FileSystem a
--   = ReadFile FilePath (String -> a)
--   | WriteFile FilePath String a
--   deriving (Functor)
-- @
--
-- The library answers two questions that arise once there is more than one
-- such functor:
--
-- 1. How do two effects become one?  With the coproduct '(:+:)' (see
--    "Coproducts of functors").
-- 2. How is a program written against several effects interpreted?  With the
--    free monad 'Free', the fold 'foldFree' and the 'Exec' class (see "The
--    free monad" and "Executing effects").
--
-- == The coproduct
--
-- @f :+: g@ holds either a layer of @f@ ('Left'') or a layer of @g@
-- ('Right'').  A stack of effects is a nest of coproducts, right-associated:
--
-- @
-- type App = FileSystem :+: Logger :+: Teletype
-- @
--
-- The coproduct is regular: its 'Functor' instance is derived and only maps
-- under whichever side is present.
--
-- == Choosing an effect
--
-- '(:<:)' is the subtyping relation between functors: @sub :<: sup@ says that
-- @sub@ occurs somewhere in the coproduct @sup@.  'inj' moves a layer of
-- @sub@ into @sup@ and 'prj' tries to read one back out.  A smart
-- constructor is written once against @MyEffect :<: f@ and works in every
-- stack that carries @MyEffect@:
--
-- @
-- readFile' :: (FileSystem :<: f) => FilePath -> Free f String
-- readFile' path = send (ReadFile path id)
-- @
--
-- The instances make ':<:' reflexive and walk the right spine of a
-- coproduct, which is what lets a single constraint find a member at any
-- depth.
--
-- == The free monad
--
-- 'Free' @f@ turns the functor @f@ into a monad: a program is a tree of
-- layers of @f@ ending in a result ('Pure').  The @Monad@ instance substitutes
-- a continuation into every 'Pure' leaf, so a series of operations is written
-- with @do@-notation and reads like an imperative script even though nothing
-- has run yet.
--
-- == Building programs
--
-- A smart constructor is one layer of an effect lifted into a free program.
-- 'liftF' lifts a layer when the program has a single functor, 'send' does
-- the same after ':<:' locates the effect in a coproduct, and 'injectFree'
-- is the explicit combination of injection and wrapping when the layer's
-- continuation is already a program:
--
-- @
-- readCounter :: Free Counter Int
-- readCounter = liftF (ReadCounter id)
--
-- readFile :: (FileSystem :<: f) => FilePath -> Free f String
-- readFile path = send (ReadFile path id)
-- @
--
-- == Generating smart constructors and 'Exec' instances
--
-- Each smart constructor is one 'send' call and can be written by hand.  When
-- an effect has many constructors, the optional "Free.AlaCarte.TH" module
-- generates the smart constructors and their polymorphic signatures from an
-- effect declaration with Template Haskell, and can also generate the 'Exec'
-- instance from a table of handler functions.  The helper is a separate module
-- so this core module keeps @base@ as its only dependency; the package's
-- @th@ flag (on by default) can be turned off to omit the helper entirely.
--
-- == Folding and interpreting
--
-- 'foldFree' is the one function that interprets a program: it replaces every
-- 'Pure' with a function of the result and every 'Impure' layer with an
-- algebra for the functor.  Because its result type is a parameter, the same
-- program can be run into 'IO', into a pure test value, or into another
-- monad.
--
-- 'interpret' takes the common case of a monad @m@ and a natural
-- transformation @forall x. f x -> m x@, and runs the program in @m@ by
-- binding each layer's continuation.  'exec' is the specialised runner for
-- 'IO' that consumes an 'Exec' instance.
--
-- 'Exec' packages the common case of running in 'IO': an instance is one
-- function per effect, @f ('IO' a) -> 'IO' a@, and 'exec' is 'foldFree'
-- specialised to that shape.  The provided @'Exec' (f ':+:' g)@ instance
-- delegates to whichever side of the coproduct a layer belongs to, so a stack
-- of effects needs one instance per effect and no extra glue.
--
-- == A worked example
--
-- The test suite is the runnable version of this example.  Two effects and
-- one program composed over them look like this:
--
-- @
-- data Logger a = Log String a deriving (Functor)
--
-- instance Exec Logger where
--   execAlgebra (Log message next) = putStrLn message >> next
--
-- logMsg :: (Logger :<: f) => String -> Free f ()
-- logMsg message = send (Log message ())
--
-- greet :: (Logger :<: f) => Free f ()
-- greet = do
--   logMsg "hello"
--   logMsg "world"
--
-- main :: IO ()
-- main = exec (greet :: Free Logger ())
-- @
--
-- The annotation in @main@ pins the effect stack to @Logger@; with two
-- effects the program would be annotated as
-- @Free (Logger :+: FileSystem) ()@ instead.
--
-- == Laws and guarantees
--
-- * 'inj' and 'prj' agree on a member: for a layer @x@ of @sub@,
--   @prj (inj x) == Just x@.  A layer of another member of a coproduct gives
--   'Nothing' from 'prj'.
-- * 'liftF' wraps a layer in 'Impure' with 'Pure' continuations;
--   @send@ is @injectFree . fmap Pure@ and @liftF@ is @Impure . fmap Pure@.
--   A smart constructor built with either has the same behaviour as the
--   explicit form.
-- * 'interpret' @run@ folds with @pure@ and @\\layer -> run layer >>= id@: each
--   layer becomes the action @run@ returns and its continuation is bound.
-- * 'exec' is 'foldFree' with 'return' and 'execAlgebra'; a program's effects
--   are performed in the order the layers appear in its tree.
--
-- The fold 'foldFree' satisfies its two defining equations:
--
-- @
-- foldFree pure' impure (Pure x)   = pure' x
-- foldFree pure' impure (Impure t) = impure (fmap (foldFree pure' impure) t)
-- @
--
-- == Implementation notes
--
-- * '(:+:)' is kind-polymorphic (@k -> 'Type'@) rather than restricted to
--   @'Type' -> 'Type'@.  The free monad uses it at @'Type' -> 'Type'@, and
--   the generality lets the same coproduct compose other functor-shaped
--   types without a second operator.
-- * The right-hand ':<:' instance is @OVERLAPPABLE@.  When the effect is the
--   left side of a coproduct, both the left instance and the right instance
--   match; marking the right one @OVERLAPPABLE@ makes GHC choose the more
--   specific left instance, which is the one-layer case.
-- * The @INLINEABLE@ pragmas on the instance methods expose these small
--   functions to GHC in downstream modules, so smart constructors and
--   coproduct interpretation can be inlined; they do not change what the
--   functions compute.
module Free.AlaCarte
  ( -- * Coproducts of functors
    (:+:) (..)
  , (:<:) (..)
    -- * The free monad
  , Free (..)
  , liftF
  , send
  , injectFree
    -- * Folding and interpreting
  , foldFree
  , interpret
    -- * Executing effects
  , Exec (..)
  , exec
  ) where

import Data.Kind

-- | The coproduct of two functors.
--
-- A value of @f :+: g@ is /either/ one layer of @f@ (tagged 'Left'') /or/
-- one layer of @g@ (tagged 'Right''); the derived 'Functor' instance maps
-- under whichever side is present and leaves the tag alone.
--
-- @
-- type App = FileSystem :+: Logger :+: Teletype
-- @
--
-- The operator is right-associative at precedence 8, the fixity used in the
-- Data types à la Carte paper.  It is kind-polymorphic, so it composes
-- functors over any result kind @k@:
--
-- @
-- (:+:) :: (k -> Type) -> (k -> Type) -> k -> Type
-- @
--
-- At @k = 'Type'@ this is the coproduct used by 'Free'.
infixr 8 :+:

type (:+:) :: forall {k}. (k -> Type) -> (k -> Type) -> k -> Type
data (f :+: g) e
  = Left' (f e)
  -- ^ A layer of the left functor.
  | Right' (g e)
  -- ^ A layer of the right functor.
  deriving (Functor)

-- | @sub :<: sup@ says that the functor @sub@ occurs somewhere in the
-- coproduct @sup@.
--
-- This is the subtyping class of Data types à la Carte.  Its two methods move
-- a single /layer/ of an effect between functors:
--
-- * 'inj' widens a layer of @sub@ into a layer of @sup@.
-- * 'prj' narrows a layer of @sup@ back to @sub@, returning 'Nothing' when
--   the layer belongs to another member of the coproduct.
--
-- Smart constructors are written once against the constraint and work in
-- every stack that carries the effect:
--
-- @
-- getChar :: (Teletype :<: f) => Free f Char
-- getChar = injectFree (GetChar Pure)
-- @
--
-- The relation is witnessed by three instances: it is reflexive, it finds
-- the left member of a coproduct, and it searches the right member.  GHC
-- solves the constraint at compile time, so the search costs nothing at run
-- time.
type (:<:) :: (Type -> Type) -> (Type -> Type) -> Constraint
class (Functor sub, Functor sup) => sub :<: sup where
  -- | Inject one layer of @sub@ into @sup@.
  --
  -- For the reflexive instance this is 'id', for the left of a coproduct it
  -- is 'Left'', and for the right it recurses through 'Right''.
  inj :: sub a -> sup a

  -- | Project one layer of @sub@ out of @sup@, when @sup@ holds one.
  --
  -- The reflexive instance always succeeds; the coproduct instances return
  -- 'Nothing' when the layer belongs to the other side and recurse
  -- otherwise.  A layer of any other member of a wider coproduct is reported
  -- as 'Nothing'.
  prj :: sup a -> Maybe (sub a)

-- | Reflexivity: every functor is a member of itself.  'inj' is 'id' and
-- 'prj' is 'Just'.
--
-- @INLINEABLE@ exposes the identity injection to GHC so that it can vanish
-- when a smart constructor is specialised to a concrete stack.
instance (Functor f) => f :<: f where
  {-# INLINEABLE inj #-}
  inj :: f a -> f a
  -- A layer of a functor is already a layer of that functor.
  inj = id

  {-# INLINEABLE prj #-}
  prj :: f a -> Maybe (f a)
  -- The projection of a functor out of itself cannot fail.
  prj = Just

-- | The left member of a coproduct.
--
-- 'inj' wraps the layer in 'Left'' and 'prj' unwraps it.  A layer that came
-- from the right side is not a member of the left functor, so 'prj' reports
-- 'Nothing'.
instance (Functor f, Functor g) => f :<: (f :+: g) where
  {-# INLINEABLE inj #-}
  inj :: f a -> (f :+: g) a
  inj = Left'

  {-# INLINEABLE prj #-}
  prj :: (f :+: g) a -> Maybe (f a)
  prj = \case
    Left' e -> Just e
    Right' _e -> Nothing

-- | A member found in the right-hand side of a coproduct.
--
-- The constraint @f :<: g@ is solved by GHC and this instance simply pushes
-- 'Right'' around the recursive call.  It is @OVERLAPPABLE@ because when @f@
-- is the left side of the coproduct both this instance and @f :<: (f :+: g)@
-- match; the more specific left instance has to win, and that is the
-- one-layer case.
instance {-# OVERLAPPABLE #-} (Functor f, Functor g, f :<: g, Functor h) => f :<: (h :+: g) where
  {-# INLINEABLE inj #-}
  inj :: f a -> (h :+: g) a
  -- A member deeper in the stack is reached from the right side.
  inj = Right' . inj

  {-# INLINEABLE prj #-}
  prj :: (h :+: g) a -> Maybe (f a)
  prj = \case
    -- The layer belongs to the left side of this coproduct, so it is not the
    -- member we are looking for.
    Left' _e -> Nothing
    -- The layer belongs to the right side; keep looking inside it.
    Right' e -> prj e

-- | The free monad over a functor @f@.
--
-- A program is either a finished result ('Pure') or one layer of @f@
-- ('Impure') around the rest of the program.  The layer's result type is
-- instantiated at @'Free' f a@, which is what makes each constructor a node
-- whose continuation is a subprogram.
--
-- 'Free' is the left adjoint of the forgetful functor from monads to
-- functors: any functor @f@ gives a monad 'Free' @f@, and an algebra
-- @f b -> b@ extends to a fold of programs (see 'foldFree').
--
-- The 'Functor' instance maps over the /result/ of a finished program and
-- leaves the effect layers alone: effects are rewritten only by an
-- interpreter.
type Free :: (Type -> Type) -> Type -> Type
data Free f a
  = Pure a
  -- ^ A finished result.
  | Impure (f (Free f a))
  -- ^ One layer of the functor around the rest of the program.
  deriving (Functor)

-- | The applicative instance of the free monad.
--
-- @'pure' = 'Pure'@.  For '<*>', a finished function program is applied by
-- mapping the function over the argument program; an unfinished function
-- program keeps its layer and pushes the application into its continuation.
--
-- '(*>)' and '(<*)' are written out as structural recursion as well.  The
-- default @(*>) = liftA2 (flip const)@ maps over the whole right-hand
-- program at every step, which makes @replicateM_@ quadratic in the number
-- of steps; the direct definition keeps building a sequential program
-- linear.
--
-- This is the structural recursion of the free monad, written out rather
-- than derived through @ap@, so it follows the shape of the program tree.
instance (Functor f) => Applicative (Free f) where
  {-# INLINEABLE pure #-}
  pure :: a -> Free f a
  -- A value is a finished program with no effects.
  pure = Pure

  {-# INLINEABLE (<*>) #-}
  (<*>) :: Free f (a -> b) -> Free f a -> Free f b
  -- A finished function is applied by mapping it over the argument.
  Pure f <*> t = fmap f t
  -- A layer is preserved, with the application pushed into its
  -- continuation.
  Impure f <*> t = Impure (fmap (<*> t) f)

  {-# INLINEABLE (*>) #-}
  (*>) :: Free f a -> Free f b -> Free f b
  -- A finished left program runs the right one.
  Pure _ *> t = t
  -- A layer on the left is preserved and the right program is appended to
  -- its continuation; the right program is not traversed while building.
  Impure f *> t = Impure (fmap (*> t) f)

  {-# INLINEABLE (<*) #-}
  (<*) :: Free f a -> Free f b -> Free f a
  -- A finished left result has to run the right program to reach the end.
  Pure x <* t = t *> Pure x
  -- A layer on the left is preserved; the right program runs after the rest
  -- of the left program.
  Impure f <* t = Impure (fmap (<* t) f)

-- | The monad instance of the free monad.
--
-- @(>>=)@ substitutes a continuation into the leaves of a program: a
-- 'Pure' result is handed to the continuation, and an 'Impure' layer is kept
-- with the continuation bound under the functor.  Nothing is interpreted
-- here; the effects are still waiting for 'foldFree' or 'exec'.
instance (Functor f) => Monad (Free f) where
  {-# INLINEABLE (>>=) #-}
  (>>=) :: Free f a -> (a -> Free f b) -> Free f b
  -- A finished program is exactly the value the continuation expects.
  Pure x >>= f = f x
  -- A layer is kept; the rest of the program is bound under the functor, so
  -- the substitution reaches every continuation of the layer.
  Impure t >>= f = Impure (fmap (>>= f) t)

-- | Lift one layer of a functor into a free program.
--
-- @liftF layer@ wraps @layer@ in 'Impure' and replaces every continuation
-- with 'Pure', so the result is a one-step program whose result is the
-- layer's result type.  It is the shortest way to write a smart constructor
-- when the program has a single effect:
--
-- @
-- data Counter a = ReadCounter (Int -> a) | AddCounter Int a
--   deriving (Functor)
--
-- readCounter :: Free Counter Int
-- readCounter = liftF (ReadCounter id)
-- @
--
-- With a coproduct, use 'send' to inject the effect first; with an explicit
-- continuation, use 'injectFree'.
liftF :: (Functor f) => f a -> Free f a
liftF = Impure . fmap Pure

-- | Lift one layer of a member effect into a free program over a coproduct.
--
-- @send layer@ first locates the layer's functor in the coproduct with
-- ':<:' (through 'inj'), then lifts it with 'liftF'.  It is the shortest way
-- to write a smart constructor for an effect that is one member of a stack:
--
-- @
-- readFile :: (FileSystem :<: f) => FilePath -> Free f String
-- readFile path = send (ReadFile path id)
-- @
--
-- @send@ is @'injectFree' . 'fmap' 'Pure'@: the continuation given by the
-- layer becomes the end of the program, and the caller sequences further
-- steps with the 'Monad' instance.  The optional "Free.AlaCarte.TH" module
-- generates smart constructors of this shape from an effect declaration.
send :: (g :<: f) => g a -> Free f a
send = injectFree . fmap Pure

-- | Fold a free program into a value of type @b@.
--
-- @foldFree pure' impure@ replaces every 'Pure' leaf with @pure'@ and every
-- 'Impure' layer with @impure@ applied to the layer whose subprograms have
-- already been folded:
--
-- @
-- foldFree pure' impure (Pure x)   = pure' x
-- foldFree pure' impure (Impure t) = impure (fmap (foldFree pure' impure) t)
-- @
--
-- The two arguments are the two halves of an interpreter:
--
-- * @a -> b@ lifts a finished result of the embedded language into the
--   result type;
-- * @f b -> b@ interprets one layer of the effect, with its continuation
--   already interpreted.
--
-- The result type @b@ is a parameter, so the same program can be run into
-- 'IO' (see 'exec', where @b = 'IO' a@), into a pure value, or into another
-- monad.  The fold is structurally recursive on the program tree and is the
-- unique function satisfying the two equations above.
foldFree ::
  forall f a b.
  (Functor f) =>
  (a -> b) ->
  (f b -> b) ->
  Free f a ->
  b
foldFree pure' impure = go
  where
    -- The worker is given its own signature so that the type variables from
    -- the @forall@ above stay in scope (ScopedTypeVariables) and the
    -- recursion is pinned to the same @f@, @a@ and @b@ as the outer call.
    go :: Free f a -> b
    go = \case
      -- A finished program is interpreted by the value handler.
      Pure x -> pure' x
      -- A layer is interpreted by the algebra, after the fold has been
      -- mapped over the layer's continuations.
      Impure t -> impure (fmap go t)

-- | Interpret a free program in any monad with a natural transformation.
--
-- @interpret run@ folds the program, replacing each layer of @f@ with the
-- action @run@ returns in @m@ and binding the layer's continuation.  Nothing
-- in the runner is specific to 'IO': the monad @m@ can be a state or reader
-- monad, a test monad, or 'IO' itself.
--
-- @
-- data Counter a = ReadCounter (Int -> a) | AddCounter Int a
--   deriving (Functor)
--
-- counterToState :: Counter x -> State Int x
-- counterToState = \\case
--   ReadCounter next -> get >>= next
--   AddCounter n next -> modify (+ n) >> next
--
-- runCounter :: Free Counter a -> State Int a
-- runCounter = interpret counterToState
-- @
--
-- 'interpret' @run@ is 'foldFree' with 'pure' and
-- @\\layer -> run layer >>= id@.  For 'IO' the specialised 'exec' is the
-- runner that consumes an 'Exec' instance.
interpret ::
  forall f m a.
  (Functor f, Monad m) =>
  (forall x. f x -> m x) ->
  Free f a ->
  m a
interpret run = foldFree pure (\layer -> run layer >>= id)

-- | Interpret a free program into 'IO' using its 'Exec' instance.
--
-- This is 'foldFree' specialised to a result of type @'IO' a@:
--
-- @
-- exec = foldFree return execAlgebra
-- @
--
-- A 'Pure' result is returned unchanged and each layer of the effect is
-- performed by the 'Exec' instance for the functor.  For a coproduct, the
-- @'Exec' (f ':+:' g)@ instance chooses the side the layer came from, so
-- @exec@ runs a program whose layers belong to any member of the stack.
exec :: (Exec f) => Free f a -> IO a
exec = foldFree return execAlgebra

-- | A coproduct is executable when both of its sides are executable: a
-- 'Left'' layer is delegated to @f@'s instance and a 'Right'' layer to
-- @g@'s.
--
-- This is what lets 'exec' interpret a stack built with ':+:' by peeling one
-- side of the coproduct at a time until it reaches the effect that owns the
-- layer.
instance (Exec f, Exec g) => Exec (f :+: g) where
  {-# INLINEABLE execAlgebra #-}
  execAlgebra = \case
    -- The layer belongs to the left effect.
    Left' e -> execAlgebra e
    -- The layer belongs to the right effect.
    Right' e -> execAlgebra e

-- | A functor whose layers can be performed in 'IO'.
--
-- An 'Exec' instance is the concrete implementation of one effect.  The
-- method receives one layer of the effect whose continuation has already
-- been interpreted into an 'IO' action; it performs the effect and continues:
--
-- @
-- data Logger a = Log String a deriving (Functor)
--
-- instance Exec Logger where
--   execAlgebra (Log message next) = putStrLn message >> next
-- @
--
-- With one instance per effect and the supplied 'Exec' instance for ':+:',
-- a stack of effects is interpreted by 'exec' without further plumbing.  The
-- instance can be written by hand, or generated from a table of handlers with
-- the optional "Free.AlaCarte.TH" module.
type Exec :: (Type -> Type) -> Constraint
class (Functor f) => Exec f where
  -- | Perform one layer of the effect, whose continuation is already an
  -- 'IO' action.
  execAlgebra :: f (IO a) -> IO a

-- | Lift one layer of a member effect @g@ into a free program over @f@.
--
-- This is the body of a smart constructor: the constraint @g :<: f@ locates
-- @g@ inside the coproduct @f@ and 'inj' widens the layer before 'Impure'
-- wraps it as one step of a free program.
--
-- @
-- readFile' :: (FileSystem :<: f) => FilePath -> Free f String
-- readFile' path = injectFree (ReadFile path Pure)
-- @
--
-- The layer's continuation is @'Pure'@ because a smart constructor returns a
-- one-step program; a caller sequences it with @do@-notation and the 'Monad'
-- instance substitutes the rest of the program into that 'Pure'.  For the
-- common case where the layer's continuation should simply be 'Pure', 'send'
-- applies the injection and the wrapping in one step.
injectFree :: (g :<: f) => g (Free f a) -> Free f a
injectFree = Impure . inj
