{-# LANGUAGE GADTs #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This module defines the multi-thread backend for the `Network` monad.
module Choreography.Network.Local where

import Choreography.Location
import Choreography.Network
import Control.Concurrent
import Control.Monad
import Control.Monad.Freer
import Control.Monad.IO.Class
import Data.HashMap.Strict (HashMap, (!))
import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.Singletons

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

runNetworkLocal :: forall k m a. (MonadIO m, Hashable (Demote k)) => LocalConfig k -> LocTm k -> Network k m a -> m a
runNetworkLocal cfg self = interpFreer handler
  where
    handler :: forall b. NetworkSig k m b -> m b
    handler (Run m) = m
    handler (Send a l) = liftIO $ writeChan ((locToBuf cfg ! l) ! self) (show a)
    handler (Recv l) = liftIO $ read <$> readChan ((locToBuf cfg ! self) ! l)
    handler (BCast a) = mapM_ handler $ fmap (Send a) (locs cfg)

instance Hashable (Demote k) => Backend k (LocalConfig k) where
  runNetwork = runNetworkLocal
