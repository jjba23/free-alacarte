-- free-alacarte --- the Free a la Carte specification
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

module Free.AlaCarte.Test where

import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Free.AlaCarte
import Free.AlaCarte.TH
  ( deriveExec
  , deriveSmartConstructors
  , deriveSmartConstructorsWith
  )
import Relude
import Test.Hspec
import Test.QuickCheck qualified as QC

data FileSystem a
  = MyReadFile FilePath (Either UnicodeException Text -> a)
  | MyWriteFile FilePath Text a
  deriving (Functor)

instance Exec FileSystem where
  execAlgebra = \case
    MyReadFile path next -> do
      rawFileContents <- readFileBS path
      next (decodeUtf8' rawFileContents)
    MyWriteFile path fileContents next -> do
      _ <- writeFileText path fileContents
      next

-- | A natural transformation from the filesystem effect into 'IO', used as
-- the argument of 'interpret'.  Unlike 'execAlgebra', the continuation
-- returns a plain value, so each branch wraps it back in 'IO'.
runFileSystem :: FileSystem x -> IO x
runFileSystem = \case
  MyReadFile path next -> do
    rawFileContents <- readFileBS path
    pure (next (decodeUtf8' rawFileContents))
  MyWriteFile path fileContents next -> do
    _ <- writeFileText path fileContents
    pure next

myReadFile :: (FileSystem :<: f) => FilePath -> Free f (Either UnicodeException Text)
myReadFile path = send (MyReadFile path id)

myWriteFile :: (FileSystem :<: f) => FilePath -> Text -> Free f ()
myWriteFile path fileContents = send (MyWriteFile path fileContents ())

data Logger a = LogInfo Text a deriving (Functor)

instance Exec Logger where
  execAlgebra (LogInfo message next) = putTextLn message >> next

logInfo :: (Logger :<: f) => Text -> Free f ()
logInfo message = send (LogInfo message ())

-- | A pure natural transformation from the logger effect: it discards the
-- message and keeps the continuation.
logToMaybe :: Logger x -> Maybe x
logToMaybe (LogInfo _message next) = Just next

-- | Two small effects used to check the ':<:' injections directly.
data LeftEffect a = LeftEffect Int a
  deriving (Eq, Show, Functor)

data RightEffect a = RightEffect String a
  deriving (Eq, Show, Functor)

-- | A counter effect and a pure fold that threads its state through the
-- program.  It uses only 'base', so it can be interpreted anywhere.
data Counter a
  = ReadCounter (Int -> a)
  | AddCounter Int a
  deriving (Functor)

readCounter :: Free Counter Int
readCounter = liftF (ReadCounter id)

addCounter :: Int -> Free Counter ()
addCounter n = liftF (AddCounter n ())

runCounter :: Free Counter a -> (Int, a)
runCounter program = foldFree (\x s -> (s, x)) step program 0
  where
    step = \case
      ReadCounter next -> \s -> next s s
      AddCounter n next -> \s -> next (s + n)

-- | A trace effect and a pure interpreter that collects its messages in
-- order; the QuickCheck laws run over programs built from it.
data Trace a = Trace String a
  deriving (Eq, Show, Functor)

traceMsg :: String -> Free Trace ()
traceMsg message = liftF (Trace message ())

runTrace :: Free Trace a -> (a, [String])
runTrace = foldFree (\x -> (x, [])) step
  where
    step (Trace message (result, messages)) = (result, message : messages)

-- | A record effect used to check the Template Haskell generator on record
-- constructors.
data Recorded a = Recorded
  { recordedName :: String
  , recordedNext :: a
  }
  deriving (Eq, Show, Functor)

deriveSmartConstructors ''Recorded

runRecorded :: Free Recorded a -> ([String], a)
runRecorded = foldFree (\x -> ([], x)) $ \layer ->
  let (names, result) = recordedNext layer
   in (recordedName layer : names, result)

-- | A second effect to check the renaming variant of the generator.
data Ping a = Ping String a
  deriving (Eq, Show, Functor)

deriveSmartConstructorsWith ("my" ++) ''Ping

runPing :: Free Ping a -> ([String], a)
runPing = foldFree (\x -> ([], x)) step
  where
    step (Ping message (messages, result)) = (message : messages, result)

-- | A multi-parameter effect: the last type variable is the result and
-- @store@ is an effect parameter.  The generated smart constructors quantify
-- both the parameter and the effect stack.
data KV store a
  = LookupKV store String (Maybe String -> a)
  | StoreKV store String String a
  deriving (Functor)

deriveSmartConstructors ''KV

type KVHandle = IORef.IORef (Map.Map String String)

handleLookupKV :: KVHandle -> String -> (Maybe String -> IO r) -> IO r
handleLookupKV ref key next = do
  table <- IORef.readIORef ref
  next (Map.lookup key table)

handleStoreKV :: KVHandle -> String -> String -> IO r -> IO r
handleStoreKV ref key value next = do
  IORef.modifyIORef' ref (Map.insert key value)
  next

deriveExec
  [t| KV KVHandle |]
  [ ('LookupKV, 'handleLookupKV)
  , ('StoreKV, 'handleStoreKV)
  ]

-- | A GADT-declared effect with continuation fields and an existential
-- constructor carrying a constraint.
data Gadget a where
  GadgetAsk :: IORef.IORef Int -> (Int -> a) -> Gadget a
  GadgetAdd :: IORef.IORef Int -> Int -> a -> Gadget a
  GadgetShow :: (Show x) => x -> (String -> a) -> Gadget a

instance Functor Gadget where
  fmap f (GadgetAsk ref next) = GadgetAsk ref (f . next)
  fmap f (GadgetAdd ref n next) = GadgetAdd ref n (f next)
  fmap f (GadgetShow value next) = GadgetShow value (f . next)

deriveSmartConstructors ''Gadget

handleGadgetAsk :: IORef.IORef Int -> (Int -> IO r) -> IO r
handleGadgetAsk ref next = IORef.readIORef ref >>= next

handleGadgetAdd :: IORef.IORef Int -> Int -> IO r -> IO r
handleGadgetAdd ref n next = IORef.modifyIORef' ref (+ n) >> next

handleGadgetShow :: (Show x) => x -> (String -> IO r) -> IO r
handleGadgetShow value next = next (show value)

deriveExec
  [t| Gadget |]
  [ ('GadgetAsk, 'handleGadgetAsk)
  , ('GadgetAdd, 'handleGadgetAdd)
  , ('GadgetShow, 'handleGadgetShow)
  ]

-- | A multi-parameter GADT effect, combining a parameter and a GADT result.
data MultiGadget store a where
  MultiRead :: store -> (Int -> a) -> MultiGadget store a
  MultiWrite :: store -> Int -> a -> MultiGadget store a

instance Functor (MultiGadget store) where
  fmap f (MultiRead store next) = MultiRead store (f . next)
  fmap f (MultiWrite store n next) = MultiWrite store n (f next)

deriveSmartConstructors ''MultiGadget

handleMultiRead :: IORef.IORef Int -> (Int -> IO r) -> IO r
handleMultiRead ref next = IORef.readIORef ref >>= next

handleMultiWrite :: IORef.IORef Int -> Int -> IO r -> IO r
handleMultiWrite ref n next = IORef.writeIORef ref n >> next

deriveExec
  [t| MultiGadget (IORef.IORef Int) |]
  [ ('MultiRead, 'handleMultiRead)
  , ('MultiWrite, 'handleMultiWrite)
  ]

-- | A regular ADT with an existential constructor and a plain constructor.
data Existential a
  = forall x. (Show x) => ExistentialShow x (String -> a)
  | ExistentialPlain String a

instance Functor Existential where
  fmap f (ExistentialShow value next) = ExistentialShow value (f . next)
  fmap f (ExistentialPlain message next) = ExistentialPlain message (f next)

deriveSmartConstructors ''Existential

handleExistentialShow :: (Show x) => x -> (String -> IO r) -> IO r
handleExistentialShow value next = next (show value)

handleExistentialPlain :: String -> IO r -> IO r
handleExistentialPlain _message next = next

deriveExec
  [t| Existential |]
  [ ('ExistentialShow, 'handleExistentialShow)
  , ('ExistentialPlain, 'handleExistentialPlain)
  ]

-- | A multi-parameter newtype whose only field is the continuation.
newtype ReaderEff store a = ReaderEff (store -> a)
  deriving (Functor)

deriveSmartConstructors ''ReaderEff

runReaderEff :: Free (ReaderEff Int) a -> Int -> Maybe a
runReaderEff program environment =
  interpret (\(ReaderEff next) -> Just (next environment)) program

freealacarteSpec :: SpecWith ()
freealacarteSpec = do
  describe "Free a la Carte" $ do
    describe "using the FileSystem free monad" $ do
      it "can read from file successfully" $ do
        fileContents <- exec @FileSystem $ myReadFile "./resources/test/file-0.txt"
        second T.strip fileContents `shouldBe` Right "Free a la Carte"
      it "can write to file successfully" $ do
        exec @FileSystem $ myWriteFile "./resources/test/some-test-file.txt" "Free a la Carte"
      it "can lift a layer into a single effect with liftF" $ do
        exec @FileSystem $
          liftF (MyWriteFile "./resources/test/some-test-file.txt" "Free a la Carte" ())
      it "can interpret a program with a natural transformation" $ do
        fileContents <- interpret runFileSystem $ myReadFile "./resources/test/file-0.txt"
        second T.strip fileContents `shouldBe` Right "Free a la Carte"
    describe "using the Logger free monad" $ do
      it "can log to stdout" $ do
        exec @Logger $ logInfo "Free a la Carte"
      it "can interpret a program into a pure monad" $ do
        interpret logToMaybe (logInfo "Free a la Carte") `shouldBe` Just ()
    describe "using FileSystem :+: Logger monads" $ do
      it "can read a file's contents to stdout" $ do
        exec @(FileSystem :+: Logger) $ readFileContentsToStdout "./resources/test/file-0.txt"
    describe "using the :<: injections directly" $ do
      it "projects a left member and rejects the right" $ do
        let layer = inj (LeftEffect 1 ()) :: (LeftEffect :+: RightEffect) ()
        (prj layer :: Maybe (LeftEffect ())) `shouldBe` Just (LeftEffect 1 ())
        (prj layer :: Maybe (RightEffect ())) `shouldBe` Nothing
      it "projects a right member and rejects the left" $ do
        let layer = inj (RightEffect "x" ()) :: (LeftEffect :+: RightEffect) ()
        (prj layer :: Maybe (RightEffect ())) `shouldBe` Just (RightEffect "x" ())
        (prj layer :: Maybe (LeftEffect ())) `shouldBe` Nothing
      it "finds a member nested in the right of a coproduct" $ do
        let layer = inj (RightEffect "x" ()) :: (LeftEffect :+: RightEffect :+: LeftEffect) ()
        (prj layer :: Maybe (RightEffect ())) `shouldBe` Just (RightEffect "x" ())
    describe "folding pure programs" $ do
      it "counts with liftF and foldFree" $ do
        runCounter (do
          addCounter 2
          addCounter 3
          readCounter) `shouldBe` (5, 5)
      it "folds a traced program into its messages" $ do
        snd (runTrace (do
          traceMsg "first"
          traceMsg "second")) `shouldBe` ["first", "second"]
      it "foldFree Pure Impure keeps a program's behaviour" $ do
        let program :: Free Trace ()
            program = do
              traceMsg "a"
              traceMsg "b"
        runTrace (foldFree Pure Impure program) `shouldBe` runTrace program
    describe "laws" $ do
      it "keeps the order of arbitrary trace messages" $ do
        QC.quickCheck $ \(msgs :: [String]) ->
          snd (runTrace (mapM_ traceMsg msgs)) == msgs
      it "honours the monad right identity" $ do
        QC.quickCheck $ \(msgs :: [String]) ->
          let program = mapM_ traceMsg msgs
          in runTrace (program >>= pure) == runTrace program
      it "round-trips the left effect through inj and prj" $ do
        QC.quickCheck $ \(n :: Int) ->
          let layer = inj (LeftEffect n ()) :: (LeftEffect :+: RightEffect) ()
          in (prj layer :: Maybe (LeftEffect ())) == Just (LeftEffect n ())
    describe "Template Haskell smart constructors" $ do
      it "generates smart constructors for record constructors" $ do
        runRecorded (do
          recorded "one"
          recorded "two") `shouldBe` (["one", "two"], ())
      it "can rename the generated smart constructors" $ do
        runPing (do
          myPing "first"
          myPing "second") `shouldBe` (["first", "second"], ())
      it "handles a multi-parameter effect and a concrete Exec instance" $ do
        tableRef <- IORef.newIORef Map.empty :: IO KVHandle
        found <- exec @(KV KVHandle) $ do
          storeKV tableRef "greeting" "hello"
          lookupKV tableRef "greeting"
        missing <- exec @(KV KVHandle) $ lookupKV tableRef "missing"
        found `shouldBe` Just "hello"
        missing `shouldBe` Nothing
      it "handles GADT constructors and existentials" $ do
        counter <- IORef.newIORef 10
        (total, shown) <- exec @Gadget $ do
          gadgetAdd counter 5
          current <- gadgetAsk counter
          shown <- gadgetShow (current :: Int)
          pure (current, shown)
        total `shouldBe` 15
        shown `shouldBe` "15"
      it "handles existential constructors in a regular ADT" $ do
        result <- exec @Existential $ do
          firstValue <- existentialShow (42 :: Int)
          existentialPlain "ignored"
          secondValue <- existentialShow True
          pure (firstValue, secondValue)
        result `shouldBe` ("42", "True")
      it "handles a multi-parameter GADT and its generated Exec instance" $ do
        ref <- IORef.newIORef 0 :: IO (IORef.IORef Int)
        result <- exec @(MultiGadget (IORef.IORef Int)) $ do
          multiWrite ref 3
          multiRead ref
        result `shouldBe` 3
      it "handles a multi-parameter newtype continuation" $ do
        let program :: Free (ReaderEff Int) Int
            program = readerEff
        runReaderEff program 7 `shouldBe` Just 7

readFileContentsToStdout :: (Logger :<: f, FileSystem :<: f) => FilePath -> Free f ()
readFileContentsToStdout path = do
  maybeFileContents <- myReadFile path
  either (logInfo . T.pack . show) logInfo maybeFileContents
