{-# LANGUAGE OverloadedStrings #-}

module LivroRemoveR where

import Foundation
import Yesod.Persist
import Yesod.Core
import Model
import Database.Persist (delete, deleteWhere, (==.))

postLivroRemoveR :: LivroId -> Handler Html
postLivroRemoveR lid = do
    runDB $ do
        deleteWhere [VendaLivro ==. lid]
        delete lid
    redirect LivroListarR