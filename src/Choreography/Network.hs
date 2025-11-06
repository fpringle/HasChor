{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

{- | This module defines the `Network` monad, which represents programs run on
 individual nodes in a distributed system with explicit sends and receives.
 To run a `Network` program, we provide a `runNetwork` function that supports
 multiple message transport backends.
-}
module Choreography.Network where

import Choreography.Location
import Effectful
import Effectful.TH

-- * The Network monad

-- | Effect signature for the `Network` monad.
data Network k :: Effect where
  -- | Local computation.
  Run ::
    m a ->
    Network k m a
  -- | Sending.
  Send ::
    Show a =>
    a ->
    LocTm k ->
    Network k m ()
  -- | Receiving.
  Recv ::
    Read a =>
    LocTm k ->
    Network k m a
  -- | Broadcasting.
  BCast ::
    Show a =>
    a ->
    Network k m ()

{- | Monad that represents network programs.
 type Network m = Freer (NetworkSig m)
-}

-- * Network operations

makeEffect ''Network

broadcast :: (Show a, Network k :> es) => a -> Eff es ()
broadcast = bCast

-- * Message transport backends

{- | A message transport backend defines a /configuration/ of type @c@ that
 carries necessary bookkeeping information, then defines @c@ as an instance
 of `Backend` and provides a `runNetwork` function.
-}
class Backend k c where
  runNetwork :: (IOE :> es) => c -> LocTm k -> Eff (Network k : es) a -> Eff es a
