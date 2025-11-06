{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | This module defines `Choreo`, the monad for writing choreographies.
module Choreography.Choreo where

import Choreography.Location
import Choreography.Network
import Control.Monad.Freer
import Data.Singletons

-- * The Choreo monad

{- | A constrained version of `unwrap` that only unwraps values located at a
 specific location.
-}
type Unwrap l = forall a. a @ l -> a

{- | Effect signature for the `Choreo` monad. @m@ is a monad that represents
 local computations.
-}
data ChoreoSig k m a where
  Local ::
    Sing (l :: k) ->
    (Unwrap l -> m a) ->
    ChoreoSig k m (a @ l)
  Comm ::
    (Show a, Read a) =>
    Sing (l :: k) ->
    a @ l ->
    Sing (l' :: k) ->
    ChoreoSig k m (a @ l')
  Cond ::
    (Show a, Read a) =>
    Sing (l :: k) ->
    a @ l ->
    (a -> Choreo k m b) ->
    ChoreoSig k m b

-- | Monad for writing choreographies.
type Choreo k m = Freer (ChoreoSig k m)

-- | Run a `Choreo` monad directly.
runChoreo :: Monad m => Choreo k m a -> m a
runChoreo = interpFreer handler
  where
    handler :: Monad m => ChoreoSig k m a -> m a
    handler (Local _ m) = wrap <$> m unwrap
    handler (Comm _ a _) = return $ (wrap . unwrap) a
    handler (Cond _ a c) = runChoreo $ c (unwrap a)

-- | Endpoint projection.
epp :: forall k m a. (SingKind k, Eq (Demote k)) => Choreo k m a -> LocTm k -> Network k m a
epp c l' = interpFreer handler c
  where
    handler :: forall b. ChoreoSig k m b -> Network k m b
    handler (Local l m)
      | toLocTm l == l' = wrap <$> run (m unwrap)
      | otherwise = return Empty
    handler (Comm s a r)
      | toLocTm s == toLocTm r = return $ wrap (unwrap a)
      | toLocTm s == l' = send (unwrap a) (toLocTm r) >> return Empty
      | toLocTm r == l' = wrap <$> recv (toLocTm s)
      | otherwise = return Empty
    handler (Cond l a c')
      | toLocTm l == l' = broadcast (unwrap a) >> epp (c' (unwrap a)) l'
      | otherwise = recv (toLocTm l) >>= \x -> epp (c' x) l'

-- * Choreo operations

-- | Perform a local computation at a given location.
locally ::
  -- | Location performing the local computation.
  Sing (l :: k) ->
  -- | The local computation given a constrained
  -- unwrap funciton.
  (Unwrap l -> m a) ->
  Choreo k m (a @ l)
locally l m = toFreer (Local l m)

-- | Communication between a sender and a receiver.
(~>) ::
  (Show a, Read a) =>
  -- | A pair of a sender's location and a value located
  -- at the sender
  (Sing (l :: k), a @ l) ->
  -- | A receiver's location.
  Sing (l' :: k) ->
  Choreo k m (a @ l')
(~>) (l, a) l' = toFreer (Comm l a l')

-- | Conditionally execute choreographies based on a located value.
cond ::
  (Show a, Read a) =>
  -- | A pair of a location and a scrutinee located on
  -- it.
  (Sing (l :: k), a @ l) ->
  -- | A function that describes the follow-up
  -- choreographies based on the value of scrutinee.
  (a -> Choreo k m b) ->
  Choreo k m b
cond (l, a) c = toFreer (Cond l a c)

-- | A variant of `~>` that sends the result of a local computation.
(~~>) ::
  (Show a, Read a) =>
  -- | A pair of a sender's location and a local
  -- computation.
  (Sing (l :: k), Unwrap l -> m a) ->
  -- | A receiver's location.
  Sing (l' :: k) ->
  Choreo k m (a @ l')
(~~>) (l, m) l' = do
  x <- l `locally` m
  (l, x) ~> l'

{- | A variant of `cond` that conditonally executes choregraphies based on the
 result of a local computation.
-}
cond' ::
  (Show a, Read a) =>
  -- | A pair of a location and a local
  -- computation.
  (Sing (l :: k), Unwrap l -> m a) ->
  -- | A function that describes the follow-up
  -- choreographies based on the result of the
  -- local computation.
  (a -> Choreo k m b) ->
  Choreo k m b
cond' (l, m) c = do
  x <- l `locally` m
  cond (l, x) c
