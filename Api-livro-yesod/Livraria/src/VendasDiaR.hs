{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module VendasDiaR where

import Foundation
import Model
import Yesod.Core
import Yesod.Persist
import Data.Time.Calendar

getVendasDiaR :: Day -> Handler Html
getVendasDiaR dia = do
    livros <- runDB $ do
        vendas <- selectList [VendaDatado ==. dia] []
        mapM (get404 . vendaLivro . entityVal) vendas
    defaultLayout [whamlet|
        <p> Livros vendidos no dia #{show dia}
        <table>
            <thead>
                <tr>
                    <th> Plataforma
                    <th> Titulo
                    <th> Autor
                    <th> Valor
            <tbody>
                $forall Livro plataforma titulo autor valor <- livros
                    <tr>
                        <td> #{show plataforma}
                        <td> #{titulo}
                        <td> #{autor}
                        <td> #{valor}
    |]