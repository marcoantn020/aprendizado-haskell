{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
module Pagina1 where

import Foundation
import Yesod.Core

data Pessoa = Pessoa {pessoaNome :: String}

--getPagina1R :: Handler TypedContent
--getPagina1R = error "GET:: Rota pagina 1 não implementada"
getPagina1R :: Handler Html
getPagina1R = do
    let pessoa  = Pessoa "Marco Antonio"
    let corParagrafo :: String
        corParagrafo = "corParagrafo"
    defaultLayout $ do
        [whamlet|
            <h1> Livraria
            <p .#{corParagrafo}> Iniciando o projeto da Livraria com Yesod.
            <h2> Linguagens de programação
            <ul #livrosID>
                <li #haskellID> Haskell
                <li #javaID> Java 11
                <li #csID> C#
                <li #clouhureID> (((Clojure)))
            <footer onclick=emitirMensagemRodape()> Pagina feita por: #{pessoaNome pessoa}
        |]
        toWidget [julius|
            function emitirMensagemRodape () {
                alert("Voce clicou no rodape")
            }
        |]
        toWidget [lucius|
            @corTitulo: #00FF00;
            h1 {
                color: #{corTitulo};
            }
            .#{corParagrafo} {
                color: #FF0000;
            }
        |]
--        toWidget [cassius|
--            @corTitulo: #00FF00;
--            h1 {
--                color: #{corTitulo};
--            }
--            .#{corParagrafo} {
--                color: #FF0000;
--            }
--        |]



postPagina1R :: Handler TypedContent
postPagina1R = error "POST:: Rota pagina 1 não implementada"