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
import Effectful
import GHC.Generics
import System.Environment
import Web.HttpApiData

-- Step 1: Defining locations
data Party = Alice
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

-- Step 2: Writing a choreography
choreography :: (Choreo Party :> es, IOE :> es) => Eff es (() @ 'Alice)
choreography = do
  SAlice `locally` \_ -> liftIO $ putStrLn "Hello, world!"

-- Step 3: Projecting and running the chreography
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["alice"] -> void . runEff $ runChoreography cfg choreography Alice
    [loc] -> error $ "invalid location: " <> loc
    _ -> error "wrong usage: must provide exactly one location"
  where
    -- Step 4: Mapping locations to HTTP ports
    cfg =
      mkHttpConfig
        [ (Alice, ("localhost", 4242))
        ]
