{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}

module Main where

import Choreography
import Control.Monad
import Data.Proxy
import Effectful
import System.Environment

-- Step 1: Defining locations
alice :: Proxy "alice"
alice = Proxy

-- Step 2: Writing a choreography
choreography :: (Choreo :> es, IOE :> es) => Eff es (() @ "alice")
choreography = do
  alice `locally` \_ -> liftIO $ putStrLn "Hello, world!"

-- Step 3: Projecting and running the chreography
main :: IO ()
main = do
  args <- getArgs
  case args of
    [loc] -> void . runEff $ runChoreography cfg choreography loc
    _ -> error "wrong usage: must provide exactly one location"
  where
    -- Step 4: Mapping locations to HTTP ports
    cfg =
      mkHttpConfig
        [ ("alice", ("localhost", 4242))
        ]
