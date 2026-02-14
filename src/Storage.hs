{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Storage where 

import User
import Control.Monad.State (State, modify, gets)
import Data.List (find)
import Data.Maybe (isJust)

newtype Password = Password String 

data RegistrationError = UserExists

class Monad m => Storage m where 
    addUser :: Username -> Email -> Password -> m (Either RegistrationError User)
    userExists :: Username -> m Bool

newtype InMem a = InMem (State [(User, String)] a)
    deriving (Functor, Applicative, Monad)

instance Storage InMem where 
    addUser username email password = InMem $ do 
        let InMem state = userExists username
        exists <- state
        if exists then return $ Left UserExists
        else do 
            let user = User email username "" Nothing
            modify ((user, "") :)
            return $ Right user

    userExists usernameTarget = InMem $ gets $ 
        isJust . find ((== usernameTarget) . username . fst)