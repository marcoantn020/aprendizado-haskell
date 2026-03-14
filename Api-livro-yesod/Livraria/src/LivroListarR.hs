{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module LivroListarR where

import Foundation
import Yesod.Persist
import Model
import Yesod.Core
import Database.Persist (selectList, Entity(..))
import Database.Persist.Sql (fromSqlKey, SelectOpt(LimitTo, OffsetBy))
import Data.Text (unpack)

getLivroListarR :: Handler Html
getLivroListarR = do
    mpag <- lookupGetParam "pag"
    mqt  <- lookupGetParam "qt"

    let pag :: Int
        pag = maybe 1 (max 1 . read . unpack) mpag

        qt :: Int
        qt  = maybe 20 (max 1 . read . unpack) mqt

    livros <- runDB $ selectList [] [LimitTo qt, OffsetBy ((pag - 1) * qt)]

    defaultLayout [whamlet|
        <p>Página: #{pag} / Qt: #{qt}
        <table>
            <thead>
                <tr>
                    <th>ID
                    <th>Plataforma
                    <th>Titulo
                    <th>Autor
                    <th>Valor
            <tbody>
                $forall Entity lid l <- livros
                    <tr>
                        <td>
                            <a href=@{LivroR lid}>#{fromSqlKey lid}
                        <td> #{show $ livroPlataforma l}
                        <td> #{show $ livroTitulo l}
                        <td> #{show $ livroAutor l}
                        <td> #{show $ livroValor l}
    |]