{-# LANGUAGE OverloadedStrings #-}

module LivroAlterarR where

import Foundation
import Model
import Yesod.Persist
import Yesod.Core

postLivroAlterarR:: LivroId -> Handler Html
postLivroAlterarR lid = do
    runDB $ update lid [LivroValor =. 200]
    redirect $ LivroR lid