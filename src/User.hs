module User where 

newtype Email = Email String
    deriving (Eq)
newtype Username = Username String
    deriving (Eq)
newtype Image = Image String

data User = User { email :: Email
                 , username :: Username 
                 , bio :: String 
                 , image :: Maybe Image }