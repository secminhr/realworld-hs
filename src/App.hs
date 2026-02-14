module App where 

import Storage (RegistrationError (UserExists), Storage (addUser), Password (Password))
import User (User, Username (Username), Email (Email))
import Data.Map as Map

data RegisterRequest = RegisterRequest 
    { username :: String 
    , email :: String 
    , password :: String }


newtype StatusCode = StatusCode Int 
conflict = StatusCode 409
created = StatusCode 201

data Success a = Success StatusCode a 
data AppError = AppError StatusCode (Map String [String])

register :: Storage s => RegisterRequest -> s (Either AppError (Success User))
register (RegisterRequest username email password) = do
    result <- addUser (Username username) (Email email) (Password password)
    return $ case result of 
        Left UserExists -> Left $ 
            AppError conflict $ Map.singleton "username" ["has already been taken"]
        Right user -> Right $ 
            Success created user