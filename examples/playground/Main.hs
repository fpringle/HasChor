{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Control.Monad
import Data.Hashable
import Data.Singletons.TH
import GHC.Generics
import System.Environment
import Web.HttpApiData

-- Step 1: Defining locations

data Party = Alice | Bob
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

-- Step 2: Writing a choreography
choreography :: Choreo Party IO (() @ 'Alice)
choreography = do
  SAlice `locally` \_ -> putStrLn "Hello, world!"

-- Step 3: Projecting and running the chreography
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["alice"] -> void $ runChoreography cfg choreography Alice
    [loc] -> error $ "Invalid party: " <> loc
    _ -> error "wrong usage: must provide exactly one location"
  where
    -- Step 4: Mapping locations to HTTP ports
    cfg =
      mkHttpConfig
        [ (Alice, ("localhost", 4242))
        ]
