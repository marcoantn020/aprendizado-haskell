{-# LANGUAGE TemplateHaskell #-}

module Extra where

import Database.Persist.TH

data Plataforma = Inpresso | Ebook
    deriving (Show, Read, Enum, Bounded, Eq)

derivePersistField "Plataforma"