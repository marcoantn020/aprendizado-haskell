{-# LANGUAGE OverloadedStrings    #-}
{-# LANGUAGE TemplateHaskell      #-}
{-# LANGUAGE ViewPatterns         #-}

{-# OPTIONS_GHC -fno-warn-orphans #-}
module Application where

import Foundation
import Yesod.Core

import Add
import Home
import Pagina1
import LivroR
import LivroListarR
import LivroAddR
import LivroRemoveR
import LivroAlterarR
import VendasDiaR

mkYesodDispatch "App" resourcesApp
