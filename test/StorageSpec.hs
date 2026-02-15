{-# LANGUAGE ImpredicativeTypes, LambdaCase, OverloadedStrings #-}

module StorageSpec (spec) where 
import Test.Hspec (Spec, describe, runIO, HasCallStack)

import Storage
import User (Username(Username), Email (Email), User (User))
import Data.Either (isRight)
import Test.QuickCheck.Monadic (monadicIO, assert, run, pre)
import Test.QuickCheck (Property, Positive (Positive), Testable)
import Test.Hspec.QuickCheck (prop)
import Control.Monad.State (MonadState (put), runState)
import Data.IORef (readIORef, writeIORef, newIORef)
import Control.Applicative (Alternative(empty))
import Control.Monad (replicateM)
import PersistentStorage (Persistent (Persistent), migrateAll, PersistentUser)
import Database.Persist.Sqlite (runMigration, runSqlPersistM, wrapConnection, PersistQueryWrite (deleteWhere), Filter, runMigrationQuiet)
import Database.Sqlite (open)
import Data.Maybe (isNothing)

type IOAdapter m = Storage m => (forall a. m a -> IO a, m ())

-- monadicIO is chosen here since we think db will be in IO, use monadicIO saves some time (maybe?)
userExistsAfterRegisterSuccessful :: Storage m => IOAdapter m -> String -> Property
userExistsAfterRegisterSuccessful (ioRunner, reset) username = let runner = run . ioRunner in monadicIO $ do
    runner reset

    result <- runner $ addUser (Username username) (Email "") (Password "")
    pre $ isRight result

    exists <- runner $ userExists (Username username)
    assert exists

subsequentRegisterShouldFailAfterFirstTime :: (Storage m) => IOAdapter m -> String -> Positive Int -> Property 
subsequentRegisterShouldFailAfterFirstTime (ioRunner, reset) username (Positive n) = let runner = run . ioRunner in monadicIO $ do 
    runner reset 

    _ <- runner $ addUser (Username username) (Email "") (Password "")
    -- after first register, doesn't matter the result, the following register should fail

    results <- replicateM n (runner $ addUser (Username username) (Email "") (Password ""))
    assert $ all (\case
                    Left UserExists -> True 
                    _ -> False) results

registerSuccessIfUserNotExists :: Storage m => IOAdapter m -> String -> String -> Property
registerSuccessIfUserNotExists (ioRunner, reset) username email = let runner = run . ioRunner in monadicIO $ do
    runner reset

    let name = Username username
    let mail = Email email

    exists <- runner $ userExists name
    pre $ not exists

    registerUser <- runner $ addUser name mail (Password "")
    case registerUser of 
        Left _ -> assert False 
        Right (User retEmail retName retBio retImg) -> assert $ 
            retEmail == mail && retName == name && retBio == "" && isNothing retImg

spec :: Spec
spec = do
    describe "User exists after register successful" $
        userExistsAfterRegisterSuccessful `worksIn` dbs 
        
    describe "Registration" $ do 
        describe "failed if user already exists" $
            subsequentRegisterShouldFailAfterFirstTime `worksIn` dbs
        
        describe "success with specified data if user does not exist" $
            registerSuccessIfUserNotExists `worksIn` dbs

dbs :: [(HasCallStack, Testable prop) => (forall m. Storage m => IOAdapter m -> prop) -> Spec]
dbs = [inMemProp, tempPersistentProp]

worksIn :: Testable p =>
    (forall m. Storage m => IOAdapter m -> p) -> 
    [(HasCallStack, Testable p) => (forall m. Storage m => IOAdapter m -> p) -> Spec] -> 
    Spec
worksIn p = mapM_ (\db -> db p)

inMemProp :: (HasCallStack, Testable prop) => (forall m. Storage m => IOAdapter m -> prop) -> Spec
inMemProp p = do 
    ref <- runIO $ newIORef empty
    prop "works in InMem" $ p (inMemTransform ref, resetMem)
    where 
        inMemTransform ioref (InMem s) = do 
            current <- readIORef ioref
            let (ret, next) = runState s current
            writeIORef ioref next 
            return ret
        resetMem = InMem (put [])

tempPersistentProp :: (HasCallStack, Testable prop) => (forall m. Storage m => IOAdapter m -> prop) -> Spec
tempPersistentProp p = do 
    conn <- runIO $ open ":memory:"
    backend <- runIO $ wrapConnection conn (\_ _ _ _ -> return ())
    prop "works in tempPersistent" $ p (persistentTransform backend, resetPersistent)
    where 
        persistentTransform backend (Persistent action) = runSqlPersistM action backend
        resetPersistent = Persistent $ do
            runMigrationQuiet migrateAll
            deleteWhere ([] :: [Filter PersistentUser])