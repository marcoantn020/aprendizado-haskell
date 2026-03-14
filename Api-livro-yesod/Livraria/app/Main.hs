import Application () -- for YesodDispatch instance
import Foundation
import Yesod.Core
import Database.Persist.Sql
import Database.Persist.Sqlite
import Control.Monad.Logger (runNoLoggingT)
import Model (migrateAll)

import Data.Text (pack)

main :: IO ()
main = do
    appConnPool <- runNoLoggingT $ createSqlitePool (pack "livraria.sqlite") 10
    runSqlPool (runMigration migrateAll) appConnPool
    warp 3000 (App appConnPool)
