{-# LANGUAGE OverloadedStrings #-}

module LivroAddR where

import Foundation
import Yesod.Persist
import Model
import Yesod.Core
import Extra (Plataforma(Ebook))

postLivroAddR :: Handler Html
postLivroAddR = do
    let livro = Livro Ebook "Haskell Rocks" "Simon Peyton Jones" 100
    res <- runDB $ insertBy livro
    let lid = either entityKey id res
    redirect $ LivroR lid