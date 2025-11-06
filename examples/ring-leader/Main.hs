{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Choreography.Choreo
import Data.Hashable
import Data.Singletons.TH
import Effectful
import Effectful.State.Dynamic
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Node = A | B | C | D
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Node where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Node where toUrlPiece = defToUrlPiece

genSingletons [''Node]

-- an edge of the ring is represented as a tuple of two locaitons l and l' where
-- l is on the left of l'
data Edge
  = forall l l'.
    Edge (SNode l) (SNode l')

-- a ring is a sequence of edges
type Ring = [Edge]

type Label = Int

-- ringLeader :: Ring -> Choreo (StateT Label IO) ()
ringLeader :: forall es. (Choreo Node :> es, State Label :> es, IOE :> es) => Ring -> Eff es ()
ringLeader ring = loop ring
  where
    loop :: Ring -> Eff es ()
    loop [] = loop ring
    loop (x : xs) = do
      finished <- talkToRight x
      if finished
        then return ()
        else loop xs

    constGet :: Unwrap l -> Eff es Label
    constGet _ = get

    talkToRight :: Edge -> Eff es Bool
    talkToRight (Edge left right) = do
      labelLeft <- (left, constGet) ~~> right
      labelRight <- right `locally` constGet

      finished <-
        right `locally` \un ->
          return $ un labelLeft == un labelRight

      cond (right, finished) \case
        True -> do
          right `locally` \_ -> liftIO $ putStrLn "I'm the leader"
          return True
        False -> do
          right `locally` \un -> put (max (un labelLeft) (un labelRight))
          return False

ring =
  [ Edge SA SB
  , Edge SB SC
  , Edge SC SD
  , Edge SD SA
  ]

main :: IO ()
main = do
  [loc] <- getArgs
  let node = case loc of
        "A" -> A
        "B" -> B
        "C" -> C
        "D" -> D
  putStrLn "Please input a label:"
  label :: Label <- read <$> getLine
  runEff $ runStateShared label (runChoreography config (ringLeader ring) node)
  return ()
  where
    config =
      mkHttpConfig
        [ (A, ("localhost", 4242))
        , (B, ("localhost", 4343))
        , (C, ("localhost", 4444))
        , (D, ("localhost", 4545))
        ]
