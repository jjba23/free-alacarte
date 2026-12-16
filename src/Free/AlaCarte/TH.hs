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
-- an effect declaration.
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
-- The generated signatures are polymorphic over the effect stack, exactly as
-- if the functions had been written by hand with 'send'.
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
-- letter lower-cased (@LogLine@ becomes @logLine@).  Use
-- 'deriveSmartConstructorsWith' for a different naming rule, or
-- 'deriveSmartConstructorsFor' for several effect types in one splice.
--
-- Supported constructors are ordinary (non-GADT) constructors whose last
-- field is either the effect's type variable @a@ or a single-argument
-- continuation @r -> a@.  A constructor of another shape is reported as a
-- compile-time error naming the effect type.
deriveSmartConstructors :: Name -> Q [Dec]
deriveSmartConstructors = deriveSmartConstructorsWith lowerFirst

-- | Generate smart constructors for several effect types in one splice.
--
-- @
-- deriveSmartConstructorsFor [''Logger, ''Repository, ''Command]
-- @
deriveSmartConstructorsFor :: [Name] -> Q [Dec]
deriveSmartConstructorsFor names = concat <$> mapM deriveSmartConstructors names

-- | Like 'deriveSmartConstructors', but rename the generated functions.
--
-- The argument receives the constructor name as a string (for example
-- @\"LogLine\"@) and returns the name of the function to generate.  Use it
-- to add a prefix or suffix when two effects have constructors with the same
-- name:
--
-- @
-- deriveSmartConstructorsWith (\"logger\" ++) ''Logger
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
