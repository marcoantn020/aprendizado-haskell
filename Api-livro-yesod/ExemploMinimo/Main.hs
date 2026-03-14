{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
module Main where

import Yesod

data Aplicacao = Aplicacao

mkYesod "Aplicacao" [parseRoutes|
/ HomeR GET
|]

instance Yesod Aplicacao

getHomeR :: Handler Html
getHomeR = defaultLayout [whamlet|Minha primeira aplicação Yesod!|]

main :: IO ()
main = warp 8080 Aplicacao