-- free-alacarte --- the Free a la Carte specification
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

module Free.AlaCarte.Test where

import Data.Text qualified as T
import Free.AlaCarte
import Relude
import Test.Hspec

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

readFileContentsToStdout :: (Logger :<: f, FileSystem :<: f) => FilePath -> Free f ()
readFileContentsToStdout path = do
  maybeFileContents <- myReadFile path
  either (logInfo . T.pack . show) logInfo maybeFileContents
