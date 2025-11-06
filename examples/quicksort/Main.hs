{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Choreography.Network.Local
import Control.Concurrent.Async (mapConcurrently_)
import Data.Hashable
import Data.Singletons.TH
import Effectful
import GHC.Generics
import Web.HttpApiData

data Party = Primary | Worker1 | Worker2
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

quicksort ::
  (Choreo Party :> es) =>
  SParty a ->
  SParty b ->
  SParty c ->
  [Int] @ a ->
  Eff es ([Int] @ a)
quicksort a b c lst = do
  isEmpty <- a `locally` \unwrap -> pure (null (unwrap lst))
  cond (a, isEmpty) \case
    True -> do
      a `locally` \_ -> pure []
    False -> do
      smaller <- (a, \unwrap -> let { x : xs = unwrap lst } in pure [i | i <- xs, i <= x]) ~~> b
      smaller' <- quicksort b c a smaller
      smaller'' <- (b, smaller') ~> a
      bigger <- (a, \unwrap -> let { x : xs = unwrap lst } in pure [i | i <- xs, i > x]) ~~> c
      bigger' <- quicksort c a b bigger
      bigger'' <- (c, bigger') ~> a
      a `locally` \unwrap -> pure $ unwrap smaller'' ++ [head (unwrap lst)] ++ unwrap bigger''

mainChoreo :: (Choreo Party :> es, IOE :> es) => Eff es ()
mainChoreo = do
  lst <- SPrimary `locally` \_ -> do return [1, 6, 5, 3, 4, 2, 7, 8]
  sorted <- quicksort SPrimary SWorker1 SWorker2 lst
  SPrimary `locally` \unwrap -> do
    liftIO $ print (unwrap sorted)
    return ()
  return ()

main :: IO ()
main = do
  config <- mkLocalConfig locs
  mapConcurrently_ (runEff . runChoreography config mainChoreo) locs
  return ()
  where
    locs = [Primary, Worker1, Worker2]
