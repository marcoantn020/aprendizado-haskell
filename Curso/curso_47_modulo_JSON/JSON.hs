module JSON (
    JData(..)
    ,getString
    ,getInt
    ,getDouble
    ,getBool
    ,getObject
    ,getArray
) where

data JData = JString String
                | JNumber Double
                | JBool Bool
                | JNull
                | JObject [(String, JData)]
                | JArray [JData]
                    deriving (Show, Eq, Ord)

getString :: JData -> Maybe String
getString (JString str) = Just str
getString _              = Nothing

getInt :: JData -> Maybe Integer
getInt (JNumber num) = Just (truncate num)
getInt _             = Nothing

getDouble :: JData -> Maybe Double
getDouble (JNumber num) = Just num
getDouble _             = Nothing

getBool ::JData -> Maybe Bool
getBool (JBool bool) = Just bool
getBool _            = Nothing

getObject :: JData -> Maybe [(String, JData)]
getObject (JObject obj) = Just obj
getObject _             = Nothing

getArray :: JData -> Maybe [JData]
getArray (JArray arr) = Just arr
getArray _            = Nothing

