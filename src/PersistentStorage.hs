{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}

module PersistentStorage where 
    
import Database.Persist (PersistUniqueWrite (insertUnique_), PersistUniqueRead (getBy, existsBy), insertUniqueEntity, insertBy, Entity (Entity))
import Control.Monad.Reader (ReaderT)
import Storage (Storage (addUser, userExists), RegistrationError (UserExists, EmailTaken))
import Database.Persist.Sql (SqlBackend)
import Database.Persist.TH (share, mkPersist, sqlSettings, mkMigrate, persistLowerCase)
import Data.Text (Text, pack)
import User as U
import Data.Maybe (isJust)
import Control.Monad.Logger.CallStack (NoLoggingT)
import Conduit (ResourceT)

newtype Persistent a = Persistent (ReaderT SqlBackend (NoLoggingT (ResourceT IO)) a)
    deriving (Functor, Applicative, Monad)

share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
PersistentUser
    persistentUsername Text
    persistentEmail Text
    UniqueUsername persistentUsername 
    UniqueEmail persistentEmail
|]

instance Storage Persistent where 
    addUser username@(U.Username name) email@(U.Email mail) password = Persistent $ do 
        entity <- insertBy (PersistentUser (pack name) (pack mail))
        case entity of 
            Left (Entity _ (PersistentUser conflictUsername conflictEmail)) -> 
                if conflictUsername == pack name then return $ Left UserExists
                else return $ Left EmailTaken
            Right _ -> return $ Right $ U.User email username "" Nothing

    userExists (U.Username name) = Persistent $ existsBy (UniqueUsername (pack name))