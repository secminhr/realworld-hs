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
    
import Control.Monad.IO.Class (MonadIO)
import Database.Persist (PersistUnique, PersistRecordBackend, insertUniqueEntity, PersistUniqueWrite (insertUnique_), PersistUniqueRead (getBy))
import Control.Monad.Reader (ReaderT)
import Storage (Storage (addUser, userExists), RegistrationError (UserExists))
import Database.Persist.Sql (SqlBackend)
import Database.Persist.TH (share, mkPersist, sqlSettings, mkMigrate, persistLowerCase)
import Data.Text (Text, pack)
import User as U
import Data.Maybe (isJust)
import Control.Monad.Logger.CallStack (NoLoggingT)
import Conduit (ResourceT)

newtype Persistent a = Persistent (ReaderT SqlBackend (NoLoggingT (ResourceT IO)) a)

share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
PersistentUser
    username Text
    PersistentUsername username 
|]

instance Storage Persistent where 
    addUser username@(U.Username name) email password = Persistent $ do 
        entity <- insertUnique_ (PersistentUser (pack name))
        case entity of 
            Nothing -> return $ Left UserExists
            Just _ -> return $ Right $ U.User email username "" Nothing

    userExists (U.Username name) = Persistent $ isJust <$> getBy (PersistentUsername (pack name))