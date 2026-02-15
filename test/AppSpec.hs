{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module AppSpec(spec) where 
import Test.Hspec (describe, it)

spec = describe "success" $ do 
    it "succeess" $ do 
        True

-- import Test.Hspec (Spec, describe, it)
-- import Test.HMock (makeMockable, runMockT, ExpectContext (expect))
-- import Storage (Storage)

-- makeMockable [t|Storage|]

-- spec :: Spec
-- spec = do 
--     describe "App" $ do 
--         describe "register" $ do
--             it "should return User with code 201 and specified data if success" $ do 
--                 runMockT $ do 
--                     expect $ AddUser anything anything anything 
--                         |=> (AddUser ) 