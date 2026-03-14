{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module LivroR where

import Foundation
import Yesod.Persist
import Model (LivroId, Livro(..))
import Yesod.Core

getLivroR :: LivroId -> Handler Html
getLivroR lid = do
    livro <- runDB . get $ lid
    defaultLayout [whamlet|
        $maybe l <- livro
            <p> #{show $ livroPlataforma l}
                #{show $ livroTitulo l} por #{show $ livroAutor l}
                | Valor: #{livroValor l}
        $nothing
            <p> Não há livros com esse ID
    |]