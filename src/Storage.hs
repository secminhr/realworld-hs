{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Storage
    (Password(Password), 
    RegistrationError(UserExists, EmailTaken), 
    Storage(addUser, userExists),
    InMem(InMem)) where 

import User
import Control.Monad.State (State, modify, gets, MonadState (get))
import Data.List (find)
import Data.Maybe (isJust)

newtype Password = Password String 

data RegistrationError = UserExists | EmailTaken

class Monad m => Storage m where 
    addUser :: Username -> Email -> Password -> m (Either RegistrationError User)
    userExists :: Username -> m Bool

newtype InMem a = InMem (State [(User, String)] a)
    deriving (Functor, Applicative, Monad)

instance Storage InMem where 
    addUser username email password = InMem $ do 
        let InMem state = userExists username
        exists <- state
        currentState <- get

        if exists then return $ Left UserExists
        else if emailTaken email currentState then return $ Left EmailTaken
        else do 
            let user = User email username "" Nothing
            modify ((user, "") :)
            return $ Right user

    userExists usernameTarget = InMem $ gets $ 
        isJust . find ((== usernameTarget) . username . fst)

emailTaken :: Email -> [(User, String)] -> Bool
emailTaken emailTarget list = 
    isJust $ find (\(u, _) -> email u == emailTarget) list