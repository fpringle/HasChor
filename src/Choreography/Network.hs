{- | This module defines the `Network` monad, which represents programs run on
 individual nodes in a distributed system with explicit sends and receives.
 To run a `Network` program, we provide a `runNetwork` function that supports
 multiple message transport backends.
-}
module Choreography.Network where

import Choreography.Location
import Control.Monad.Freer
import Control.Monad.IO.Class

-- * The Network monad

-- | Effect signature for the `Network` monad.
data NetworkSig k m a where
  -- | Local computation.
  Run ::
    m a ->
    NetworkSig k m a
  -- | Sending.
  Send ::
    Show a =>
    a ->
    LocTm k ->
    NetworkSig k m ()
  -- | Receiving.
  Recv ::
    Read a =>
    LocTm k ->
    NetworkSig k m a
  -- | Broadcasting.
  BCast ::
    Show a =>
    a ->
    NetworkSig k m ()

-- | Monad that represents network programs.
type Network k m = Freer (NetworkSig k m)

-- * Network operations

-- | Perform a local computation.
run :: m a -> Network k m a
run m = toFreer $ Run m

-- | Send a message to a receiver.
send :: Show a => a -> LocTm k -> Network k m ()
send a l = toFreer $ Send a l

-- | Receive a message from a sender.
recv :: Read a => LocTm k -> Network k m a
recv l = toFreer $ Recv l

-- | Broadcast a message to all participants.
broadcast :: Show a => a -> Network k m ()
broadcast a = toFreer $ BCast a

-- * Message transport backends

{- | A message transport backend defines a /configuration/ of type @c@ that
 carries necessary bookkeeping information, then defines @c@ as an instance
 of `Backend` and provides a `runNetwork` function.
-}
class Backend k c where
  runNetwork :: MonadIO m => c -> LocTm k -> Network k m a -> m a
