{-# LANGUAGE DataKinds #-}

-- | This module defines locations and located values.
module Choreography.Location where

import Data.Singletons
import Language.Haskell.TH

-- | Term-level locations.
type LocTm k = Demote k

-- | Type-level locations.
type LocTy k = k

-- | Convert a type-level location to a term-level location.
toLocTm :: forall {k} (l :: k). (SingKind k) => Sing l -> LocTm k
toLocTm = fromSing

{- | Located values.

 @a \@ l@ represents a value of type @a@ at location @l@.
-}
data Wrapped a (l :: LocTy k)
  = -- | A located value @a \@ l@ from location @l@'s perspective.
    Wrap a
  | -- | A located value @a \@ l@ from locations other than @l@'s
    -- perspective.
    Empty

type a @ l = Wrapped a l

-- | Wrap a value as a located value.
wrap :: a -> a @ l
wrap = Wrap

{- | Unwrap a located value.

 /Note:/ Unwrapping a empty located value will throw an exception.
-}
unwrap :: a @ l -> a
unwrap (Wrap a) = a
unwrap Empty = error "this should never happen for a well-typed choreography"

-- | Define a location at both type and term levels.
mkLoc :: String -> Q [Dec]
mkLoc loc = do
  let locName = mkName loc
  let p = mkName "Data.Proxy.Proxy"
  pure [SigD locName (AppT (ConT p) (LitT (StrTyLit loc))), ValD (VarP locName) (NormalB (ConE p)) []]
