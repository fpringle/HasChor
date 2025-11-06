{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE UndecidableInstances #-}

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
import Data.Hashable (Hashable)
import Data.Singletons
import Effectful
import Effectful.Dispatch.Dynamic hiding (send)

{- | Each location is associated with a message buffer which stores messages sent
 from other locations.
-}
type MsgBuf k = HashMap (LocTm k) (Chan String)

newtype LocalConfig k = LocalConfig
  { locToBuf :: HashMap (LocTm k) (MsgBuf k)
  }

newEmptyMsgBuf :: Hashable (Demote k) => [LocTm k] -> IO (MsgBuf k)
newEmptyMsgBuf = foldM f HashMap.empty
  where
    f hash loc = do
      chan <- newChan
      return (HashMap.insert loc chan hash)

mkLocalConfig :: Hashable (Demote k) => [LocTm k] -> IO (LocalConfig k)
mkLocalConfig locs' = LocalConfig <$> foldM f HashMap.empty locs'
  where
    f hash loc = do
      buf <- newEmptyMsgBuf locs'
      return (HashMap.insert loc buf hash)

locs :: LocalConfig k -> [LocTm k]
locs = HashMap.keys . locToBuf

runNetworkLocal :: forall k a es. (IOE :> es, Hashable (Demote k)) => LocalConfig k -> LocTm k -> Eff (Network k : es) a -> Eff es a
runNetworkLocal cfg self = interpret $ \env -> \case
  Run m -> localSeqUnlift env $ \unlift -> unlift m
  Send a l -> liftIO $ writeChan ((locToBuf cfg ! l) ! self) (show a)
  Recv l -> liftIO $ read <$> readChan ((locToBuf cfg ! self) ! l)
  BCast a -> runNetworkLocal cfg self $ traverse_ (send a) (locs cfg)

instance Hashable (Demote k) => Backend k (LocalConfig k) where
  runNetwork = runNetworkLocal @k
