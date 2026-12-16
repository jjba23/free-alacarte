-- free-alacarte --- real-world use cases: CQRS and a persistence repository
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

module Free.AlaCarte.UseCases where

import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Free.AlaCarte
import Relude
import Test.Hspec

-- ---------------------------------------------------------------------------
-- CQRS: commands, a persistence repository and an audit log
-- ---------------------------------------------------------------------------

data RepoError
  = NotFound Int
  | AlreadyExists Int
  deriving (Eq, Show)

newtype Store = Store (IORef.IORef (Map Int String))

newtype Audit = Audit (IORef.IORef [String])

data Handles = Handles
  { storeHandle :: Store
  , auditHandle :: Audit
  }

-- | Persistence: load a record or save one.
data Repository a
  = FindRecord Store Int (Either RepoError String -> a)
  | SaveRecord Store Int String (Either RepoError () -> a)
  deriving (Functor)

-- | The CQRS write side: ask for a command to be executed.
data Command a
  = CreateRecord Handles Int String (Either RepoError String -> a)
  | RenameRecord Handles Int String (Either RepoError () -> a)
  deriving (Functor)

-- | An audit trail: append a line to the log.
data AuditLog a
  = LogEvent Audit String a
  deriving (Functor)

findRecord :: (Repository :<: f) => Store -> Int -> Free f (Either RepoError String)
findRecord store key = send (FindRecord store key id)

saveRecord :: (Repository :<: f) => Store -> Int -> String -> Free f (Either RepoError ())
saveRecord store key value = send (SaveRecord store key value id)

createRecord :: (Command :<: f) => Handles -> Int -> String -> Free f (Either RepoError String)
createRecord handles key value = send (CreateRecord handles key value id)

renameRecord :: (Command :<: f) => Handles -> Int -> String -> Free f (Either RepoError ())
renameRecord handles key value = send (RenameRecord handles key value id)

logEvent :: (AuditLog :<: f) => Audit -> String -> Free f ()
logEvent audit message = send (LogEvent audit message ())

instance Exec Repository where
  execAlgebra = \case
    FindRecord (Store store) key next -> do
      table <- IORef.readIORef store
      next $ maybe (Left (NotFound key)) Right (Map.lookup key table)
    SaveRecord (Store store) key value next -> do
      IORef.modifyIORef' store (Map.insert key value)
      next (Right ())

instance Exec AuditLog where
  execAlgebra (LogEvent (Audit audit) message next) = do
    IORef.modifyIORef' audit (message :)
    next

-- | A command is handled by a program over Repository :+: AuditLog, and the
-- Exec instance for Command nests exec over that smaller stack.
instance Exec Command where
  execAlgebra = \case
    CreateRecord handles key value next ->
      exec (handleCreate handles key value) >>= next
    RenameRecord handles key value next ->
      exec (handleRename handles key value) >>= next

handleCreate :: Handles -> Int -> String -> Free (Repository :+: AuditLog) (Either RepoError String)
handleCreate handles key value = do
  logEvent (auditHandle handles) ("create " ++ show key)
  found <- findRecord (storeHandle handles) key
  case found of
    Right _ -> pure (Left (AlreadyExists key))
    Left (NotFound _) -> do
      _ <- saveRecord (storeHandle handles) key value
      pure (Right value)
    Left err -> pure (Left err)

handleRename :: Handles -> Int -> String -> Free (Repository :+: AuditLog) (Either RepoError ())
handleRename handles key value = do
  logEvent (auditHandle handles) ("rename " ++ show key)
  found <- findRecord (storeHandle handles) key
  case found of
    Left err -> pure (Left err)
    Right _ -> do
      _ <- saveRecord (storeHandle handles) key value
      pure (Right ())

type App = Command :+: Repository :+: AuditLog

-- ---------------------------------------------------------------------------
-- Pure configuration: interpret a Reader-like effect into Either
-- ---------------------------------------------------------------------------

data Config a = Lookup String (Maybe String -> a)
  deriving (Functor)

lookupConfig :: (Config :<: f) => String -> Free f (Maybe String)
lookupConfig key = send (Lookup key id)

configToEither :: Map String String -> Config x -> Either String x
configToEither table = \case
  Lookup key next ->
    maybe
      (Left ("missing key: " ++ key))
      (Right . next . Just)
      (Map.lookup key table)

-- ---------------------------------------------------------------------------
-- Specifications
-- ---------------------------------------------------------------------------

useCasesSpec :: SpecWith ()
useCasesSpec = do
  describe "real-world use cases" $ do
    describe "CQRS commands over a persistence repository" $ do
      it "creates, renames and finds records, auditing every command" $ do
        storeRef <- IORef.newIORef Map.empty
        auditRef <- IORef.newIORef []
        let handles = Handles (Store storeRef) (Audit auditRef)
        created <- exec @App $ createRecord handles 1 "first"
        duplicate <- exec @App $ createRecord handles 1 "second"
        renamed <- exec @App $ renameRecord handles 1 "renamed"
        found <- exec @App $ findRecord (storeHandle handles) 1
        created `shouldBe` Right "first"
        duplicate `shouldBe` Left (AlreadyExists 1)
        renamed `shouldBe` Right ()
        found `shouldBe` Right "renamed"
        logs <- IORef.readIORef auditRef
        reverse logs `shouldBe` ["create 1", "create 1", "rename 1"]
      it "composes commands, repository reads and audit events in one program" $ do
        storeRef <- IORef.newIORef Map.empty
        auditRef <- IORef.newIORef []
        let handles = Handles (Store storeRef) (Audit auditRef)
        (created, found) <- exec @App $ do
          created <- createRecord handles 7 "seven"
          logEvent (auditHandle handles) "checked"
          found <- findRecord (storeHandle handles) 7
          pure (created, found)
        created `shouldBe` Right "seven"
        found `shouldBe` Right "seven"
        logs <- IORef.readIORef auditRef
        reverse logs `shouldBe` ["create 7", "checked"]
      it "reports NotFound for a record that was never created" $ do
        storeRef <- IORef.newIORef Map.empty
        auditRef <- IORef.newIORef []
        let handles = Handles (Store storeRef) (Audit auditRef)
        result <- exec @App $ renameRecord handles 99 "nope"
        result `shouldBe` Left (NotFound 99)

    describe "pure configuration with interpret" $ do
      it "reads every requested key when the table has them" $ do
        let table = Map.fromList [("host", "example.org"), ("port", "443")]
            result = interpret (configToEither table) $ do
              host <- lookupConfig "host"
              port <- lookupConfig "port"
              pure (host, port)
        result `shouldBe` Right (Just "example.org", Just "443")
      it "fails with the missing key name" $ do
        let table = Map.fromList [("host", "example.org")]
            result = interpret (configToEither table) (lookupConfig "port")
        result `shouldBe` Left "missing key: port"
