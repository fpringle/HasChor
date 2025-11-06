{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | This module defines `Choreo`, the monad for writing choreographies.
module Choreography.Choreo where

import Choreography.Location
import Choreography.Network
import Data.Proxy
import Effectful
import Effectful.Dispatch.Dynamic hiding (send)
import Effectful.TH
import GHC.TypeLits

-- * The Choreo monad

{- | A constrained version of `unwrap` that only unwraps values located at a
 specific location.
-}
type Unwrap l = forall a. a @ l -> a

{- | Effect signature for the `Choreo` monad. @m@ is a monad that represents
 local computations.
-}
data Choreo :: Effect where
  Local ::
    (KnownSymbol l) =>
    Proxy l ->
    (Unwrap l -> m a) ->
    Choreo m (Wrapped a l)
  Comm ::
    (Show a, Read a, KnownSymbol l, KnownSymbol l') =>
    Proxy l ->
    Wrapped a l ->
    Proxy l' ->
    Choreo m (Wrapped a l')
  Cond_ ::
    (Show a, Read a, KnownSymbol l) =>
    Proxy l ->
    Wrapped a l ->
    (a -> m b) ->
    Choreo m b

makeEffect ''Choreo

{- | Run a `Choreo` monad directly.
 runChoreo :: Monad m => Choreo m a -> m a
-}
runChoreo :: Eff (Choreo : es) a -> Eff es a
runChoreo = interpret $ \env -> \case
  Local _ m -> localSeqUnlift env $ \unlift -> wrap <$> unlift (m unwrap)
  Comm _ a _ -> return $ (wrap . unwrap) a
  Cond_ _ a c -> localSeqUnlift env $ \unlift -> unlift $ c (unwrap a)

-- | Endpoint projection.
epp :: (Network :> es) => LocTm -> Eff (Choreo : es) a -> Eff es a
epp l' = interpret $ \env -> \case
  Local l m
    | toLocTm l == l' ->
        localSeqUnlift env $ \unlift ->
          localSeqLend @'[Network] env $ \useNetwork ->
            wrap <$> unlift (useNetwork (run (raise $ m unwrap)))
    | otherwise -> return Empty
  Comm s a r
    | toLocTm s == toLocTm r -> return $ wrap (unwrap a)
    | toLocTm s == l' -> send (unwrap a) (toLocTm r) >> return Empty
    | toLocTm r == l' -> wrap <$> recv (toLocTm s)
    | otherwise -> return Empty
  Cond_ l a c
    | toLocTm l == l' -> do
        broadcast (unwrap a)
        localSeqUnlift env $ \unlift -> unlift (c (unwrap a))
    | otherwise -> do
        x <- recv (toLocTm l)
        localSeqUnlift env $ \unlift -> unlift (c x)

-- * Choreo operations

-- | Perform a local computation at a given location.
locally ::
  (KnownSymbol l, Choreo :> es) =>
  -- | Location performing the local computation.
  Proxy l ->
  -- | The local computation given a constrained
  -- unwrap funciton.
  (Unwrap l -> Eff es a) ->
  Eff es (a @ l)
locally = local

cond ::
  (Show a, Read a, KnownSymbol l, Choreo :> es) =>
  -- | A pair of a location and a scrutinee located on
  -- it.
  (Proxy l, a @ l) ->
  -- | A function that describes the follow-up
  -- choreographies based on the value of scrutinee.
  (a -> Eff es b) ->
  Eff es b
cond (l, a) = cond_ l a

-- | Communication between a sender and a receiver.
(~>) ::
  (Show a, Read a, KnownSymbol l, KnownSymbol l', Choreo :> es) =>
  -- | A pair of a sender's location and a value located
  -- at the sender
  (Proxy l, a @ l) ->
  -- | A receiver's location.
  Proxy l' ->
  Eff es (a @ l')
(~>) (l, a) = comm l a

-- | A variant of `~>` that sends the result of a local computation.
(~~>) ::
  (Show a, Read a, KnownSymbol l, KnownSymbol l', Choreo :> es) =>
  -- | A pair of a sender's location and a local
  -- computation.
  (Proxy l, Unwrap l -> Eff es a) ->
  -- | A receiver's location.
  Proxy l' ->
  Eff es (a @ l')
(~~>) (l, m) l' = do
  x <- l `locally` m
  (l, x) ~> l'

{- | A variant of `cond` that conditonally executes choregraphies based on the
 result of a local computation.
-}
cond' ::
  (Show a, Read a, KnownSymbol l, Choreo :> es) =>
  -- | A pair of a location and a local
  -- computation.
  (Proxy l, Unwrap l -> Eff es a) ->
  -- | A function that describes the follow-up
  -- choreographies based on the result of the
  -- local computation.
  (a -> Eff es b) ->
  Eff es b
cond' (l, m) c = do
  x <- l `locally` m
  cond_ l x c
