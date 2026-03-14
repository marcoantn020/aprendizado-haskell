{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
module Add where

import Foundation
import Yesod.Core

getAddR :: Int -> Int -> Handler TypedContent
getAddR x y = selectRep $ do
    provideRep $ defaultLayout $ do
        setTitle "Addition"
        [whamlet|
            $maybe _ <- maybeEven z
                <p> O numero #{z} é par
            $nothing
                <p> O numero não é par

            $forall val <- lista
                <span>o valor é #{val}</span> <br>
        |]
    provideJson $ object ["result" .= z]
  where
    z = x + y

    maybeEven :: Int -> Maybe Int
    maybeEven n
        | even n = Just n
        | otherwise = Nothing

    lista :: [Int]
    lista = [1..10]
