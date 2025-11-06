{-# LANGUAGE ExplicitNamespaces #-}

{- | This module defines the interface to HasChor. The client of the library is
 highly recommended to only use constructs exported by this module.
-}
module Choreography
  ( -- * Locations and Located Values
    LocTm
  , LocTy
  , type (@)
  , mkLoc

    -- * The Choreo monad
  , Choreo

    -- ** Choreo operations
  , locally
  , (~>)
  , (~~>)
  , cond
  , cond'

    -- * Message transport backends

    -- ** The HTTP backend
  , Host
  , Port
  , HttpConfig
  , mkHttpConfig
  , defToUrlPiece
  , defParseUrlPiece

    -- * Running choreographies
  , runChoreo
  , runChoreography
  )
where

import Choreography.Choreo
import Choreography.Location
import Choreography.Network
import Choreography.Network.Http
import Control.Monad.IO.Class
import Data.Singletons

-- | Run a choreography with a message transport backend.
runChoreography :: (Backend k config, SingKind k, Eq (Demote k), MonadIO m) => config -> Choreo k m a -> LocTm k -> m a
runChoreography cfg choreo l = runNetwork cfg l (epp choreo l)
