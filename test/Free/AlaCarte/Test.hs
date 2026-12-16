-- free-alacarte --- the Free a la Carte specification
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

{-# LANGUAGE TemplateHaskell #-}

module Free.AlaCarte.Test where

import Data.Text qualified as T
import Free.AlaCarte
import Free.AlaCarte.TH (deriveSmartConstructors, deriveSmartConstructorsWith)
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

readFileContentsToStdout :: (Logger :<: f, FileSystem :<: f) => FilePath -> Free f ()
readFileContentsToStdout path = do
  maybeFileContents <- myReadFile path
  either (logInfo . T.pack . show) logInfo maybeFileContents
