{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- free-alacarte --- Template Haskell helpers for effect declarations
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

-- |
-- Module      : Free.AlaCarte.TH
-- Description : Generate smart constructors for effect functors
-- Copyright   : (c) Josep Bigorra
-- License     : MIT
--
-- Template Haskell helpers that remove the smart-constructor boilerplate from
-- an effect declaration.  The helper is optional: the core "Free.AlaCarte"
-- module depends only on @base@, while this module uses @template-haskell@, a
-- GHC boot library.
--
-- == What it does
--
-- Given an effect functor
--
-- @
-- data Logger a = LogLine String a deriving (Functor)
-- @
--
-- 'deriveSmartConstructors' generates
--
-- @
-- logLine :: (Logger :<: f) => String -> Free f ()
-- logLine message = send (LogLine message ())
-- @
--
-- A constructor whose last field is a continuation @r -> a@ becomes a smart
-- constructor returning @Free f r@ and passing @id@ as the continuation:
--
-- @
-- data Repository a
--   = FindRecord Store Int (Either RepoError String -> a)
--
-- -- generates:
-- findRecord :: (Repository :<: f) => Store -> Int -> Free f (Either RepoError String)
-- findRecord store key = send (FindRecord store key id)
-- @
--
-- The generated signature is polymorphic over the effect stack, exactly as if
-- the function had been written by hand with 'send': it works in @Free
-- Logger@, in @Logger :+: Other@ and at any depth of a @:+:@ nest.  The type
-- variable @f@ is quantified as a specified variable, so a call site with
-- @TypeApplications@ enabled can pin the effect stack explicitly.
--
-- == How it works
--
-- A splice runs during compilation.  The generator calls @reify@ on the
-- quoted name (@''Logger@), which gives the @DataD@ or @NewtypeD@
-- declaration, its single type variable @a@ and its constructors.  For each
-- ordinary (@NormalC@) or record (@RecC@) constructor it:
--
-- 1. takes every field before the last as a function argument;
-- 2. accepts a last field @a@ (a plain result, replaced by @()@) or
--    @r -> a@ (a continuation, replaced by @id@);
-- 3. creates a fresh type variable @f@ and the constraint @Effect :<: f@;
-- 4. builds a @SigD@ signature and a @FunD@ definition whose body is
--    @send (Constructor args continuation)@;
-- 5. splices those top-level declarations into the module.
--
-- Nothing is interpreted at this stage: the generated functions are the same
-- @send@-based functions a person writes by hand.  Run GHC with
-- @-ddump-splices@ to see the exact declarations a splice adds.
--
-- The default naming rule lower-cases the first letter of the constructor name
-- (@LogLine@ becomes @logLine@).  'deriveSmartConstructorsFor' takes several
-- effect types in one splice, and 'deriveSmartConstructorsWith' passes the
-- constructor name to a naming function when a prefix, suffix or acronym rule
-- is needed.
--
-- == Supported declarations
--
-- * The effect must be a top-level @data@ or @newtype@ declaration with
--   exactly one type variable (the effect result) and at least one
--   constructor.
-- * Constructors must be ordinary or record constructors; GADT constructors,
--   existential constructors and effects with more than one type variable are
--   rejected.
-- * The final field must be exactly the effect type variable @a@ or a
--   continuation @r -> a@; a constructor with no fields or with another final
--   type is rejected.
--
-- A declaration outside these shapes fails the splice with a compile-time
-- error naming the effect type (and the constructor where the shape is
-- wrong).  Record field names and field strictness (@!@) are ignored by the
-- generated function: fields are passed positionally in declaration order,
-- with the final field replaced by @()@ or @id@.
--
-- == Trade-offs and limits
--
-- * __No run-time cost.__  A generated function is a single 'send' call,
--   identical in behaviour and run-time cost to a hand-written smart
--   constructor; there is no reflection or dispatch at run time.
-- * __Compile-time cost and a dependency.__  The helper reifies each effect
--   and builds a syntax tree while compiling, and it imports
--   @template-haskell@ (a GHC boot library, with bounds matching the
--   supported GHC releases).  Modules that import only "Free.AlaCarte" run no
--   splice; the core module still depends only on @base@.
-- * __Generated code is not in the source.__  Errors are reported at the
--   splice site rather than at a written function, and generated bindings
--   carry no Haddock comment of their own; document the naming convention at
--   the effect declaration and use @-ddump-splices@ when debugging.
-- * __Convenience, not custom sugar.__  A constructor that needs validation,
--   a different continuation or a name beyond 'deriveSmartConstructorsWith'
--   is written by hand with 'send' or @injectFree@.
-- * __Not supported yet.__  GADTs, existential constructors and effects with
--   more than one type variable are rejected
--   (<https://github.com/jjba23/free-alacarte/issues/1>); generating @Exec@
--   instances is tracked in
--   <https://github.com/jjba23/free-alacarte/issues/2>.
module Free.AlaCarte.TH
  ( deriveSmartConstructors
  , deriveSmartConstructorsFor
  , deriveSmartConstructorsWith
  ) where

import Data.Char (toLower)
import Free.AlaCarte (Free, (:<:), send)
import Language.Haskell.TH

-- | Generate a smart constructor for every constructor of an effect type.
--
-- The generated function is named after its constructor with the first
-- letter lower-cased (@LogLine@ becomes @logLine@).  Its signature carries
-- the @Effect :<: f@ constraint and its body is a single 'send' call with the
-- constructor's final field replaced by @()@ (for a plain result @a@) or
-- @id@ (for a continuation @r -> a@):
--
-- @
-- data Logger a = LogLine String a
--   deriving (Functor)
--
-- deriveSmartConstructors ''Logger
--
-- -- generates:
-- logLine :: (Logger :<: f) => String -> Free f ()
-- logLine message = send (LogLine message ())
-- @
--
-- The effect must be a top-level @data@ or @newtype@ with exactly one type
-- variable and ordinary or record constructors; see the module documentation
-- for the supported shapes.  An unsupported declaration fails at compile time
-- with an error naming the effect type.  Use 'deriveSmartConstructorsWith'
-- for a different naming rule, or 'deriveSmartConstructorsFor' for several
-- effect types in one splice.
deriveSmartConstructors :: Name -> Q [Dec]
deriveSmartConstructors = deriveSmartConstructorsWith lowerFirst

-- | Generate smart constructors for several effect types in one splice.
--
-- Each name is passed to 'deriveSmartConstructors' and the declarations are
-- concatenated into one splice:
--
-- @
-- data Logger a = LogLine String a
--   deriving (Functor)
--
-- data Counter a
--   = ReadCounter (Int -> a)
--   | AddCounter Int a
--   deriving (Functor)
--
-- deriveSmartConstructorsFor [''Logger, ''Counter]
-- @
--
-- Every type must satisfy the same shape rules as 'deriveSmartConstructors';
-- one unsupported type fails the whole splice with an error naming it.
deriveSmartConstructorsFor :: [Name] -> Q [Dec]
deriveSmartConstructorsFor names = concat <$> mapM deriveSmartConstructors names

-- | Like 'deriveSmartConstructors', but rename the generated functions.
--
-- The argument receives the constructor name as a string (for example
-- @\"LogLine\"@) and returns the name of the function to generate.  The
-- default first-letter lower-casing is not applied: the supplied function is
-- responsible for returning the complete, valid variable name.
--
-- Use it to add a prefix or suffix when two effects have constructors with the
-- same name, or to handle an acronym:
--
-- @
-- deriveSmartConstructorsWith (\"logger\" ++) ''Logger
-- -- LogLine becomes loggerLogLine
--
-- deriveSmartConstructorsWith (\\name -> \"mk\" ++ name) ''Ping
-- -- Ping becomes mkPing
-- @
deriveSmartConstructorsWith :: (String -> String) -> Name -> Q [Dec]
deriveSmartConstructorsWith rename tyName = do
  info <- reify tyName
  (tyVar, cons) <- case info of
    TyConI (DataD _ _ [tv] _ constructors _) ->
      pure (tyVarName tv, constructors)
    TyConI (NewtypeD _ _ [tv] _ constructor _) ->
      pure (tyVarName tv, [constructor])
    TyConI (DataD _ _ _ _ _ _) ->
      fail (effectError tyName "must have exactly one type variable (the effect result)")
    TyConI (NewtypeD _ _ _ _ _ _) ->
      fail (effectError tyName "must have exactly one type variable (the effect result)")
    _ -> fail (effectError tyName "is not a data or newtype declaration")
  if null cons
    then fail (effectError tyName "has no constructors")
    else concat <$> mapM (smartConstructor tyName tyVar rename) cons

tyVarName :: TyVarBndr flag -> Name
tyVarName = \case
  PlainTV name _ -> name
  KindedTV name _ _ -> name

-- | One constructor's generated signature and definition.
smartConstructor :: Name -> Name -> (String -> String) -> Con -> Q [Dec]
smartConstructor tyName tyVar rename con = do
  (ctorName, fields) <- constructorFields tyName con
  (argTypes, continuation) <- splitContinuation tyName tyVar ctorName fields
  fVar <- newName "f"
  args <- mapM (\i -> newName ("arg" ++ show i)) [1 .. length argTypes]
  let fnName = mkName (rename (nameBase ctorName))
      layer = foldl AppE (ConE ctorName) (map VarE args ++ [continuationExp continuation])
      body = AppE (VarE 'send) layer
      constraint = AppT (AppT (ConT ''(:<:)) (ConT tyName)) (VarT fVar)
      result = AppT (AppT (ConT ''Free) (VarT fVar)) (continuationType continuation)
      signature = ForallT [PlainTV fVar SpecifiedSpec] [constraint] (foldArrows argTypes result)
      functionClause = Clause (map VarP args) (NormalB body) []
  pure [SigD fnName signature, FunD fnName [functionClause]]

constructorFields :: Name -> Con -> Q (Name, [Type])
constructorFields tyName = \case
  NormalC name bangs -> pure (name, map snd bangs)
  RecC name fields -> pure (name, [fieldType | (_, _, fieldType) <- fields])
  _ -> fail (effectError tyName "has a constructor shape deriveSmartConstructors does not support")

data Continuation
  = PlainResult
  | FunctionContinuation Type

-- | Split off the last field and classify it as a plain result or a
-- continuation @r -> a@.
splitContinuation :: Name -> Name -> Name -> [Type] -> Q ([Type], Continuation)
splitContinuation tyName tyVar ctorName fields = case reverse fields of
  [] -> fail (ctorError "has no fields; the last field must be a or r -> a")
  (lastField : reversedArgs) ->
    let args = reverse reversedArgs
     in case lastField of
          VarT name
            | name == tyVar -> pure (args, PlainResult)
          AppT (AppT ArrowT result) (VarT name)
            | name == tyVar -> pure (args, FunctionContinuation result)
          _ -> fail (ctorError "must end in the effect type variable a or a continuation r -> a")
  where
    ctorError message =
      "deriveSmartConstructors: constructor "
        ++ show ctorName
        ++ " of "
        ++ show tyName
        ++ " "
        ++ message

effectError :: Name -> String -> String
effectError tyName message =
  "deriveSmartConstructors: " ++ show tyName ++ " " ++ message

continuationType :: Continuation -> Type
continuationType PlainResult = TupleT 0
continuationType (FunctionContinuation result) = result

continuationExp :: Continuation -> Exp
continuationExp PlainResult = ConE (tupleDataName 0)
continuationExp (FunctionContinuation _) = VarE 'id

foldArrows :: [Type] -> Type -> Type
foldArrows argTypes result = foldr (\argument rest -> AppT (AppT ArrowT argument) rest) result argTypes

lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (first : rest) = toLower first : rest
