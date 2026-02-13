{-# LANGUAGE ImpredicativeTypes, LambdaCase, OverloadedStrings #-}

module StorageSpec where 
import Test.Hspec (Spec, describe, runIO)

import Storage
import User (User, Username(Username), Email (Email))
import Data.Either (isRight)
import Test.QuickCheck.Monadic (monadicIO, assert, run, pre)
import Test.QuickCheck (Property, Positive (Positive))
import Test.Hspec.QuickCheck (prop)
import Control.Monad.State (MonadState (put), runState)
import Data.IORef (IORef, readIORef, writeIORef, newIORef)
import Control.Applicative (Alternative(empty))
import Control.Monad (replicateM)
import PersistentStorage (Persistent (Persistent), migrateAll, PersistentUser)
import Database.Persist.Sqlite (runMigration, SqlBackend, runSqlPersistM, wrapConnection, PersistQueryWrite (deleteWhere), Filter)
import Database.Sqlite (open)

type IOAdapter m = (forall a. m a -> IO a, m ())

-- monadicIO is chosen here since we think db will be in IO, use monadicIO saves some time (maybe?)
userExistsAfterRegisterSuccessful :: (Storage m) => IOAdapter m -> String -> Property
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

    
spec :: Spec
spec = do
    describe "User exists after register successful" $ do 
        ref <- runIO $ newIORef empty
        prop "works in InMem" $ 
            userExistsAfterRegisterSuccessful (inMemTransform ref, resetMem)

        conn <- runIO $ open ":memory:"
        backend <- runIO $ wrapConnection conn (\_ _ _ _ -> return ())
        prop "works in Persistent" $
            userExistsAfterRegisterSuccessful (persistentTransform backend, resetPersistent)

    describe "Registration failed if user already exists" $ do 
        ref <- runIO $ newIORef empty
        prop "works in InMem" $ 
            subsequentRegisterShouldFailAfterFirstTime (inMemTransform ref, resetMem)

        conn <- runIO $ open ":memory:"
        backend <- runIO $ wrapConnection conn (\_ _ _ _ -> return ())
        prop "works in Persistent" $
            subsequentRegisterShouldFailAfterFirstTime (persistentTransform backend, resetPersistent)

inMemTransform :: IORef [(User, String)] -> InMem a -> IO a 
inMemTransform ioref (InMem s) = do 
    current <- readIORef ioref
    let (ret, next) = runState s current
    writeIORef ioref next 
    return ret

resetMem :: InMem ()
resetMem = InMem (put [])

persistentTransform :: SqlBackend -> Persistent a -> IO a 
persistentTransform backend (Persistent action) = do 
    runSqlPersistM action backend

resetPersistent :: Persistent ()
resetPersistent = Persistent $ do
    runMigration migrateAll
    deleteWhere ([] :: [Filter PersistentUser])