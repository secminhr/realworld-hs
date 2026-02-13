module Storage where 

import User
import Control.Monad.State (State, modify, MonadState (get), gets)
import Data.List (insert, find)
import Data.Maybe (isJust)

newtype Password = Password String 

data RegistrationError = UserExists

class Storage m where 
    addUser :: Username -> Email -> Password -> m (Either RegistrationError User)
    userExists :: Username -> m Bool

newtype InMem a = InMem (State [(User, String)] a)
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