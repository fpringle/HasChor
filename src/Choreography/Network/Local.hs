{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | This module defines the multi-thread backend for the `Network` monad.
module Choreography.Network.Local where

import Choreography.Location
import Choreography.Network
import Control.Concurrent
import Control.Monad
import Control.Monad.IO.Class
import Data.Foldable (traverse_)
import Data.HashMap.Strict (HashMap, (!))
import Data.HashMap.Strict qualified as HashMap
import Effectful
import Effectful.Dispatch.Dynamic hiding (send)

{- | Each location is associated with a message buffer which stores messages sent
 from other locations.
-}
type MsgBuf = HashMap LocTm (Chan String)

newtype LocalConfig = LocalConfig
  { locToBuf :: HashMap LocTm MsgBuf
  }

newEmptyMsgBuf :: [LocTm] -> IO MsgBuf
newEmptyMsgBuf = foldM f HashMap.empty
  where
    f hash loc = do
      chan <- newChan
      return (HashMap.insert loc chan hash)

mkLocalConfig :: [LocTm] -> IO LocalConfig
mkLocalConfig locs' = LocalConfig <$> foldM f HashMap.empty locs'
  where
    f hash loc = do
      buf <- newEmptyMsgBuf locs'
      return (HashMap.insert loc buf hash)

locs :: LocalConfig -> [LocTm]
locs = HashMap.keys . locToBuf

runNetworkLocal :: (IOE :> es) => LocalConfig -> LocTm -> Eff (Network : es) a -> Eff es a
runNetworkLocal cfg self = interpret $ \env -> \case
  Run m -> localSeqUnlift env $ \unlift -> unlift m
  Send a l -> liftIO $ writeChan ((locToBuf cfg ! l) ! self) (show a)
  Recv l -> liftIO $ read <$> readChan ((locToBuf cfg ! self) ! l)
  BCast a -> runNetworkLocal cfg self $ traverse_ (send a) (locs cfg)

instance Backend LocalConfig where
  runNetwork = runNetworkLocal
