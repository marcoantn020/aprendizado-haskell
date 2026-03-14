{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE TypeFamilies      #-}
{-# LANGUAGE ViewPatterns      #-}
module Foundation where

import Yesod.Core
import Yesod.Persist.Core (YesodPersist(..))
import Database.Persist.Sql (ConnectionPool, runSqlPool, SqlBackend)
import Model (LivroId)
import Data.Time.Calendar

data App = App
    { appConnPool :: ConnectionPool }

instance YesodPersist App where
    type YesodPersistBackend App = SqlBackend
    runDB f = getYesod >>= runSqlPool f . appConnPool

mkYesodData "App" $(parseRoutesFile "routes.yesodroutes")

instance Yesod App
