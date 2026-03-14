-- cabal install email-validate-2.0.1 necessario instalar isso
{-# LANGUAGE OverloadedStrings #-}

import Text.Email.Validate (emailAddress, isValid, localPart, domainPart)
import Data.ByteString (ByteString)

email :: ByteString
email = "marco@gmail.com"

main = do
        print (isValid email) -- verifica se o email é valido
        let endereco = emailAddress email -- Maybe EmailAddress
        case endereco of
          Nothing -> print ("email invalido" :: ByteString)
          Just e  -> do
            print (localPart e)
            print (domainPart e)
