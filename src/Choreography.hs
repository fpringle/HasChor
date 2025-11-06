{-# LANGUAGE DataKinds #-}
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

    -- * Running choreographies
  , runChoreo
  , runChoreography
  )
where

import Choreography.Choreo
import Choreography.Location
import Choreography.Network
import Choreography.Network.Http
import Effectful

-- | Run a choreography with a message transport backend.
runChoreography :: (Backend config, IOE :> es) => config -> Eff (Choreo : Network : es) a -> LocTm -> Eff es a
runChoreography cfg choreo l = runNetwork cfg l (epp l choreo)
