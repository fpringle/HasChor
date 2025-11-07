{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Control.Monad.Trans.Class
import Control.Monad.Trans.State
import Data.Hashable
import Data.Singletons.TH
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Party = NodeA | NodeB | NodeC | NodeD
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

-- an edge of the ring is represented as a tuple of two locaitons l and l' where
-- l is on the left of l'
data Edge
  = forall l l'.
    Edge (SParty l) (SParty l')

-- a ring is a sequence of edges
type Ring = [Edge]

type Label = Int

ringLeader :: Ring -> Choreo Party (StateT Label IO) ()
ringLeader ring = loop ring
  where
    loop :: Ring -> Choreo Party (StateT Label IO) ()
    loop [] = loop ring
    loop (x : xs) = do
      finished <- talkToRight x
      if finished
        then return ()
        else loop xs

    talkToRight :: Edge -> Choreo Party (StateT Label IO) Bool
    talkToRight (Edge left right) = do
      labelLeft <- (left, const get) ~~> right
      labelRight <- right `locally` const get

      finished <-
        right `locally` \un ->
          return $ un labelLeft == un labelRight

      cond (right, finished) \case
        True -> do
          right `locally` \_ -> lift $ putStrLn "I'm the leader"
          return True
        False -> do
          right `locally` \un -> put (max (un labelLeft) (un labelRight))
          return False

ring =
  [ Edge SNodeA SNodeB
  , Edge SNodeB SNodeC
  , Edge SNodeC SNodeD
  , Edge SNodeD SNodeA
  ]

main :: IO ()
main = do
  [loc] <- getArgs
  putStrLn "Please input a label:"
  label <- read <$> getLine
  let node = case loc of
        "A" -> NodeA
        "B" -> NodeB
        "C" -> NodeC
        "D" -> NodeD
  runStateT (runChoreography config (ringLeader ring) node) label
  return ()
  where
    config =
      mkHttpConfig
        [ (NodeA, ("localhost", 4242))
        , (NodeB, ("localhost", 4343))
        , (NodeC, ("localhost", 4444))
        , (NodeD, ("localhost", 4545))
        ]
