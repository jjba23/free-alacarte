{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

-- free-alacarte --- Template Haskell helpers for effect declarations
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

-- |
-- Module      : Free.AlaCarte.TH
-- Description : Generate smart constructors and Exec instances for effect functors
-- Copyright   : (c) Josep Bigorra
-- License     : MIT
--
-- Template Haskell helpers that remove the smart-constructor and 'Exec'
-- instance boilerplate from an effect declaration.  The helper is optional:
-- the core "Free.AlaCarte" module depends only on @base@, while this module
-- uses @template-haskell@, a GHC boot library.  The package's @th@ Cabal flag
-- (enabled by default) can be turned off to build without this module and
-- without the @template-haskell@ dependency.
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
-- 'deriveExec' goes one step further and generates the 'Exec' instance itself
-- from an explicit table of handler functions:
--
-- @
-- handleLogLine :: String -> IO r -> IO r
-- handleLogLine message next = putStrLn message >> next
--
-- deriveExec [t| Logger |] [('LogLine, 'handleLogLine)]
-- -- generates:
-- -- instance Exec Logger where
-- --   execAlgebra (LogLine arg1 arg2) = handleLogLine arg1 arg2
-- @
--
-- The generated smart-constructor signatures are polymorphic over the effect
-- stack, exactly as if the functions had been written by hand with 'send':
-- they work in @Free Logger@, in @Logger :+: Other@ and at any depth of a
-- @:+:@ nest.  The type variable @f@ is quantified as a specified variable,
-- so a call site with @TypeApplications@ enabled can pin the effect stack
-- explicitly.
--
-- == How it works
--
-- A splice runs during compilation.  The generator calls @reify@ on the
-- quoted type name, which gives the @DataD@ or @NewtypeD@ declaration and its
-- constructors.
--
-- For a regular @data@ or @newtype@ declaration with more than one type
-- variable, the __last__ type variable is the effect result variable and the
-- preceding variables are __effect parameters__: an effect @Effect p@ has the
-- functor kind @Type -> Type@ while @Effect p a@ is one layer whose result is
-- @a@.  The generated smart constructor quantifies the effect parameters
-- alongside the stack @f@ and constrains @Effect p :<: f@.
--
-- For each constructor it:
--
-- 1. takes every field before the last as a function argument;
-- 2. accepts a last field @a@ (a plain result, replaced by @()@) or
--    @r -> a@ (a continuation, replaced by @id@), where @a@ is the effect
--    result variable;
-- 3. creates a fresh type variable @f@ and the constraint @Effect p :<: f@;
-- 4. builds a @SigD@ signature and a @FunD@ definition whose body is
--    @send (Constructor args continuation)@;
-- 5. splices those top-level declarations into the module.
--
-- GADT constructors (@GadtC@ and @RecGadtC@) are supported when the
-- constructor's result type is the effect type applied to its type variables,
-- for example @Effect p a@ or @Effect a@.  Existential constructors (a
-- constructor wrapped in @ForallC@, as in
-- @data Effect a = forall x. Show x => Log x a@) work too: the existential
-- type variables and their constraints are added to the generated signature.
-- In that example the generated function is
-- @log :: forall f x. (Effect :<: f, Show x) => x -> Free f ()@.
--
-- Nothing is interpreted at this stage: the generated smart constructors are
-- the same @send@-based functions a person writes by hand, and the generated
-- 'Exec' instance is the same @case@ dispatch on constructor fields that a
-- hand-written instance uses.  Run GHC with @-ddump-splices@ to see the exact
-- declarations a splice adds.
--
-- The default naming rule lower-cases the first letter of the constructor name
-- (@LogLine@ becomes @logLine@).  'deriveSmartConstructorsFor' takes several
-- effect types in one splice, and 'deriveSmartConstructorsWith' passes the
-- constructor name to a naming function when a prefix, suffix or acronym rule
-- is needed.
--
-- == Supported declarations
--
-- * The effect must be a top-level @data@ or @newtype@ declaration with at
--   least one type variable (the last one is the effect result) and at least
--   one constructor.
-- * Constructors must be ordinary, record or GADT constructors (@NormalC@,
--   @RecC@, @GadtC@, @RecGadtC@); infix constructors are not supported.
-- * Every declaration type variable may be used; for a multi-parameter effect
--   @Effect p a@ the generated signature quantifies @p@ and @f@ and constrains
--   @Effect p :<: f@.
-- * A GADT constructor's result type must be the effect type applied to type
--   variables, such as @Effect p a@ or @Effect a@; indexed result types such
--   as @Effect Int@ are rejected.
-- * For smart constructors the final field must be exactly the effect result
--   variable @a@ or a continuation @r -> a@; a constructor with no fields or
--   with another final type is rejected.
-- * Existential constructors' type variables and constraints are quantified
--   in the generated smart constructors and brought into scope by the
--   generated 'Exec' pattern matches.
--
-- A declaration outside these shapes fails the splice with a compile-time
-- error naming the effect type (and the constructor where the shape is
-- wrong).  Record field names and field strictness (@!@) are ignored by the
-- generated smart constructor: fields are passed positionally in declaration
-- order, with the final field replaced by @()@ or @id@.
--
-- == Trade-offs and limits
--
-- * __No run-time cost.__  A generated smart constructor is a single 'send'
--   call and a generated 'execAlgebra' is a direct @case@ dispatch, identical
--   in behaviour and run-time cost to hand-written code; there is no
--   reflection or dispatch at run time.
-- * __Compile-time cost and a dependency.__  The helper reifies each effect
--   and builds a syntax tree while compiling, and it imports
--   @template-haskell@ (a GHC boot library, with bounds matching the
--   supported GHC releases).  Modules that import only "Free.AlaCarte" run no
--   splice; the core module still depends only on @base@.  Building with the
--   package's @th@ flag off removes this module and that dependency entirely.
-- * __Generated code is not in the source.__  Errors are reported at the
--   splice site rather than at a written function, and generated bindings
--   carry no Haddock comment of their own; document the naming convention at
--   the effect declaration and use @-ddump-splices@ when debugging.
-- * __Convenience, not custom sugar.__  A constructor that needs validation,
--   a different continuation or a name beyond 'deriveSmartConstructorsWith'
--   is written by hand with 'send' or @injectFree@.  Likewise a hand-written
--   'Exec' instance is still the escape hatch when a handler needs a context
--   on an effect parameter or a non-standard dispatch.
-- * __Indexed GADT results.__  Only constructors that return the effect type
--   applied to type variables are supported; a GADT constructor returning
--   @Effect Int@ is rejected because such a layer is not a functor over the
--   result type.
module Free.AlaCarte.TH
  ( deriveSmartConstructors
  , deriveSmartConstructorsFor
  , deriveSmartConstructorsWith
  , deriveExec
  ) where

import Data.Char (toLower)
import Data.List (find, nubBy)
import Free.AlaCarte (Exec (..), Free, (:<:), send)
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
-- For a multi-parameter effect @Effect p a@, the last type variable @a@ is
-- the effect result, @p@ is quantified with the stack @f@, and the constraint
-- is @Effect p :<: f@.  GADT constructors whose result is @Effect p a@ and
-- existential constructors are supported as described in the module
-- documentation.  An unsupported declaration fails at compile time with an
-- error naming the effect type.  Use 'deriveSmartConstructorsWith' for a
-- different naming rule, or 'deriveSmartConstructorsFor' for several effect
-- types in one splice.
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
  decl <- reifyEffect "deriveSmartConstructors" tyName
  infos <-
    concat
      <$> mapM
        (constructorInfos "deriveSmartConstructors" decl)
        (edConstructors decl)
  concat <$> mapM (smartConstructor decl rename) infos

-- | Derive an 'Exec' instance for an effect functor from a handler table.
--
-- The first argument is the effect functor type, quoted as a type: either the
-- type constructor itself (@[t| Logger |]@) or, for a multi-parameter effect,
-- the constructor applied to its non-result parameters
-- (@[t| KV (IORef (Map String String)) |]@).  The second argument maps every
-- constructor of the declaration to the handler function that performs it:
--
-- @
-- data Logger a = LogLine String a deriving (Functor)
--
-- handleLogLine :: String -> IO r -> IO r
-- handleLogLine message next = putStrLn message >> next
--
-- deriveExec [t| Logger |] [('LogLine, 'handleLogLine)]
--
-- -- generates:
-- instance Exec Logger where
--   execAlgebra layer = case layer of
--     LogLine arg1 arg2 -> handleLogLine arg1 arg2
-- @
--
-- A handler receives the constructor's fields in declaration order.  At the
-- point the handler is called the layer is @f (IO r)@, so a constructor field
-- of type @a@ is an @IO r@ continuation and a field of type @r -> a@ is an
-- @r -> IO r@ continuation; the handler performs the effect and returns
-- @IO r@ (usually by running the continuation).  For example:
--
-- @
-- handleFindRecord ::
--   Store -> Int -> (Either RepoError String -> IO r) -> IO r
-- handleFindRecord store key next = do
--   result <- lookupStore store key
--   next result
--
-- deriveExec [t| Repository |] [('FindRecord, 'handleFindRecord)]
-- @
--
-- Every constructor of the effect must have exactly one entry in the table and
-- every key must be one of the declaration's constructors; a missing, extra
-- or duplicate constructor fails the splice with a compile-time error.
-- GADT and existential constructors work the same way as long as the effect
-- type is applied to the parameters needed by their fields.  A constructor
-- with no fields is rejected because an @Exec@ handler needs at least the
-- continuation field to produce a result.
--
-- The generated instance has no context.  For a multi-parameter effect where
-- the handlers need a concrete parameter (for example an @IORef (Map k v)@
-- handle), apply the effect type to that concrete type in the type quote:
-- @deriveExec [t| KV (IORef (Map String String)) |] [...]@.  If handlers need
-- a class constraint on an effect parameter, write the 'Exec' instance by
-- hand.
deriveExec :: Q Type -> [(Name, Name)] -> Q [Dec]
deriveExec effectTypeQ handlers = do
  effectType <- effectTypeQ
  headType <- case fst (collectAppT effectType) of
    ConT name -> pure name
    _ ->
      fail
        ( "deriveExec: "
            ++ show effectType
            ++ " is not an effect type constructor; pass [t| Effect |] or [t| Effect param |]"
        )
  decl <- reifyEffect "deriveExec" headType
  let typeArgs = snd (collectAppT effectType)
      arity = length (edTypeVars decl) - 1
  if length typeArgs /= arity
    then
      fail
        ( "deriveExec: "
            ++ show effectType
            ++ " must apply "
            ++ show headType
            ++ " to its "
            ++ show arity
            ++ " parameter(s), not to the effect result type variable"
        )
    else do
      infos <-
        concat
          <$> mapM
            (constructorInfos "deriveExec" decl)
            (edConstructors decl)
      mapM_ (rejectEmptyFields headType) infos
      validateHandlers headType infos handlers
      let instanceType = AppT (ConT ''Exec) effectType
      layerVar <- newName "layer"
      matches <- mapM (execMatch handlers) infos
      pure
        [ InstanceD
            Nothing
            []
            instanceType
            [ FunD
                'execAlgebra
                [ Clause
                    [VarP layerVar]
                    (NormalB (CaseE (VarE layerVar) matches))
                    []
                ]
            ]
        ]

-- Internal effect declaration and constructor representation.

data EffectDecl = EffectDecl
  { edName :: Name
  , edTypeVars :: [TyVarBndr Specificity]
  , edConstructors :: [Con]
  }

data ConstructorInfo = ConstructorInfo
  { ciName :: Name
  , ciFields :: [Type]
  , ciResultVar :: Name
  , ciEffectParams :: [Type]
  , ciParamBinders :: [TyVarBndr Specificity]
  , ciExtraBinders :: [TyVarBndr Specificity]
  , ciContext :: Cxt
  }

reifyEffect :: String -> Name -> Q EffectDecl
reifyEffect caller tyName = do
  info <- reify tyName
  (tvbs, cons) <- case info of
    TyConI (DataD _ _ tvs _ cs _) -> pure (tvs, cs)
    TyConI (NewtypeD _ _ tvs _ con _) -> pure (tvs, [con])
    _ -> fail (effectError caller tyName "is not a data or newtype declaration")
  if null tvbs
    then fail (effectError caller tyName "must have at least one type variable (the effect result)")
    else
      if null cons
        then fail (effectError caller tyName "has no constructors")
        else pure (EffectDecl tyName (map toSpecified tvbs) cons)

constructorInfos :: String -> EffectDecl -> Con -> Q [ConstructorInfo]
constructorInfos caller decl con = do
  let (forallBinders, context, inner) = flattenForall con
  case inner of
    NormalC name bangs ->
      pure [regularConstructor decl name (map snd bangs) forallBinders context]
    RecC name fields ->
      pure
        [ regularConstructor
            decl
            name
            [fieldType | (_, _, fieldType) <- fields]
            forallBinders
            context
        ]
    GadtC names bangs resultType ->
      mapM
        (\name -> gadtConstructor caller decl forallBinders context name (map snd bangs) resultType)
        names
    RecGadtC names fields resultType ->
      mapM
        ( \name ->
            gadtConstructor
              caller
              decl
              forallBinders
              context
              name
              [fieldType | (_, _, fieldType) <- fields]
              resultType
        )
        names
    _ ->
      fail (effectError caller (edName decl) "has a constructor shape the generator does not support")

regularConstructor ::
  EffectDecl ->
  Name ->
  [Type] ->
  [TyVarBndr Specificity] ->
  Cxt ->
  ConstructorInfo
regularConstructor decl name fields extraBinders context =
  let (params, resultVarBinder) = splitLast (edTypeVars decl)
      resultVar = tyVarName resultVarBinder
      paramTypes = map (VarT . tyVarName) params
      paramNames = map tyVarName params
      extra =
        filter
          (\binder -> tyVarName binder `notElem` (resultVar : paramNames))
          extraBinders
   in ConstructorInfo
        { ciName = name
        , ciFields = fields
        , ciResultVar = resultVar
        , ciEffectParams = paramTypes
        , ciParamBinders = params
        , ciExtraBinders = extra
        , ciContext = context
        }

gadtConstructor ::
  String ->
  EffectDecl ->
  [TyVarBndr Specificity] ->
  Cxt ->
  Name ->
  [Type] ->
  Type ->
  Q ConstructorInfo
gadtConstructor caller decl forallBinders context name fields resultType = do
  let tyName = edName decl
      (headType, resultArgs) = collectAppT resultType
      arity = length (edTypeVars decl)
      mismatch message = fail (ctorError caller tyName name message)
  if headType /= ConT tyName || length resultArgs /= arity
    then
      mismatch
        ( "must return "
            ++ show tyName
            ++ " applied to the effect's type variables"
        )
    else case reverse resultArgs of
      (VarT resultVar : reversedParams) -> do
        let paramArgs = reverse reversedParams
        paramBinders <-
          nubBy ((==) `on` tyVarName)
            <$> mapM (paramBinder caller tyName name forallBinders) paramArgs
        let paramNames = map tyVarName paramBinders
            excluded = resultVar : paramNames
            extraBinders =
              filter (\binder -> tyVarName binder `notElem` excluded) forallBinders
        pure
          ConstructorInfo
            { ciName = name
            , ciFields = fields
            , ciResultVar = resultVar
            , ciEffectParams = paramArgs
            , ciParamBinders = paramBinders
            , ciExtraBinders = extraBinders
            , ciContext = context
            }
      _ ->
        mismatch
          ( "must return "
              ++ show tyName
              ++ " with a type variable as its final result argument"
          )

paramBinder ::
  String ->
  Name ->
  Name ->
  [TyVarBndr Specificity] ->
  Type ->
  Q (TyVarBndr Specificity)
paramBinder caller tyName ctorName binders = \case
  VarT varName ->
    case find ((== varName) . tyVarName) binders of
      Just binder -> pure binder
      Nothing ->
        fail
          ( ctorError
              caller
              tyName
              ctorName
              ( "uses the type variable "
                  ++ show varName
                  ++ " in its result without quantifying it"
              )
          )
  _ ->
    fail
      ( ctorError
          caller
          tyName
          ctorName
          "must return the effect applied to type variables for its parameters"
      )

smartConstructor :: EffectDecl -> (String -> String) -> ConstructorInfo -> Q [Dec]
smartConstructor decl rename info = do
  (argTypes, continuation) <-
    splitContinuation
      "deriveSmartConstructors"
      (edName decl)
      (ciName info)
      (ciResultVar info)
      (ciFields info)
  fVar <- newName "f"
  args <- mapM (\i -> newName ("arg" ++ show i)) [1 .. length argTypes]
  let fnName = mkName (rename (nameBase (ciName info)))
      layer =
        foldl
          AppE
          (ConE (ciName info))
          (map VarE args ++ [continuationExp continuation])
      body = AppE (VarE 'send) layer
      effectType = applyType (ConT (edName decl)) (ciEffectParams info)
      stackConstraint = AppT (AppT (ConT ''(:<:)) effectType) (VarT fVar)
      binders =
        PlainTV fVar SpecifiedSpec
          : ciParamBinders info
          ++ ciExtraBinders info
      result =
        AppT
          (AppT (ConT ''Free) (VarT fVar))
          (continuationType continuation)
      signature =
        ForallT
          binders
          (stackConstraint : ciContext info)
          (foldArrows argTypes result)
      functionClause = Clause (map VarP args) (NormalB body) []
  pure [SigD fnName signature, FunD fnName [functionClause]]

rejectEmptyFields :: Name -> ConstructorInfo -> Q ()
rejectEmptyFields tyName info =
  if null (ciFields info)
    then
      fail
        ( "deriveExec: constructor "
            ++ show (ciName info)
            ++ " of "
            ++ show tyName
            ++ " has no fields; an Exec handler needs at least the continuation field"
        )
    else pure ()

validateHandlers :: Name -> [ConstructorInfo] -> [(Name, Name)] -> Q ()
validateHandlers tyName infos handlers = do
  checkDuplicates [] handlers
  let ctorNames = map ciName infos
  mapM_ (checkConstructor ctorNames) handlers
  mapM_ checkPresent ctorNames
  where
    checkDuplicates _ [] = pure ()
    checkDuplicates seen ((key, _) : rest)
      | key `elem` seen =
          fail
            ( "deriveExec: constructor "
                ++ show key
                ++ " of "
                ++ show tyName
                ++ " has more than one handler"
            )
      | otherwise = checkDuplicates (key : seen) rest
    checkConstructor ctorNames (key, _)
      | key `elem` ctorNames = pure ()
      | otherwise =
          fail
            ( "deriveExec: "
                ++ show key
                ++ " is not a constructor of "
                ++ show tyName
            )
    checkPresent ctor =
      case [handler | (key, handler) <- handlers, key == ctor] of
        [_] -> pure ()
        _ ->
          fail
            ( "deriveExec: constructor "
                ++ show ctor
                ++ " of "
                ++ show tyName
                ++ " has no handler; give one ('Constructor, 'handler) pair for every constructor"
            )

execMatch :: [(Name, Name)] -> ConstructorInfo -> Q Match
execMatch handlers info =
  case [handler | (key, handler) <- handlers, key == ciName info] of
    [handlerName] -> do
      args <- mapM (\i -> newName ("arg" ++ show i)) [1 .. length (ciFields info)]
      let conPattern = ConP (ciName info) [] (map VarP args)
          call = foldl AppE (VarE handlerName) (map VarE args)
      pure (Match conPattern (NormalB call) [])
    _ ->
      fail
        ( "deriveExec: constructor "
            ++ show (ciName info)
            ++ " has no single handler"
        )

data Continuation
  = PlainResult
  | FunctionContinuation Type

splitContinuation ::
  String ->
  Name ->
  Name ->
  Name ->
  [Type] ->
  Q ([Type], Continuation)
splitContinuation caller tyName ctorName resultVar fields = case reverse fields of
  [] ->
    fail
      ( ctorError
          caller
          tyName
          ctorName
          "has no fields; the last field must be the effect result variable or a continuation r -> a"
      )
  (lastField : reversedArgs) ->
    let args = reverse reversedArgs
     in case lastField of
          VarT name
            | name == resultVar -> pure (args, PlainResult)
          AppT (AppT ArrowT result) (VarT name)
            | name == resultVar -> pure (args, FunctionContinuation result)
          _ ->
            fail
              ( ctorError
                  caller
                  tyName
                  ctorName
                  "must end in the effect result type variable or a continuation r -> a"
              )

flattenForall :: Con -> ([TyVarBndr Specificity], Cxt, Con)
flattenForall (ForallC binders context inner) =
  let (innerBinders, innerContext, innerCon) = flattenForall inner
   in (map toSpecified binders ++ innerBinders, context ++ innerContext, innerCon)
flattenForall inner = ([], [], inner)

toSpecified :: TyVarBndr flag -> TyVarBndr Specificity
toSpecified (PlainTV name _) = PlainTV name SpecifiedSpec
toSpecified (KindedTV name _ kind) = KindedTV name SpecifiedSpec kind

tyVarName :: TyVarBndr flag -> Name
tyVarName = \case
  PlainTV name _ -> name
  KindedTV name _ _ -> name

splitLast :: [a] -> ([a], a)
splitLast [] = error "splitLast: empty list"
splitLast (first : rest) = go first rest
  where
    go lastOne [] = ([], lastOne)
    go lastOne (next : more) =
      let (prefix, lastValue) = go next more
       in (lastOne : prefix, lastValue)

collectAppT :: Type -> (Type, [Type])
collectAppT (AppT function argument) =
  let (headType, args) = collectAppT function
   in (headType, args ++ [argument])
collectAppT other = (other, [])

applyType :: Type -> [Type] -> Type
applyType = foldl AppT

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on op projection left right = op (projection left) (projection right)

effectError :: String -> Name -> String -> String
effectError caller tyName message =
  caller ++ ": " ++ show tyName ++ " " ++ message

ctorError :: String -> Name -> Name -> String -> String
ctorError caller tyName ctorName message =
  caller
    ++ ": constructor "
    ++ show ctorName
    ++ " of "
    ++ show tyName
    ++ " "
    ++ message

continuationType :: Continuation -> Type
continuationType PlainResult = TupleT 0
continuationType (FunctionContinuation result) = result

continuationExp :: Continuation -> Exp
continuationExp PlainResult = ConE (tupleDataName 0)
continuationExp (FunctionContinuation _) = VarE 'id

foldArrows :: [Type] -> Type -> Type
foldArrows argTypes result =
  foldr (\argument rest -> AppT (AppT ArrowT argument) rest) result argTypes

lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (first : rest) = toLower first : rest
