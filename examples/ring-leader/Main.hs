{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Choreography
import Choreography.Choreo
import Data.Proxy
import Effectful
import Effectful.State.Dynamic
import GHC.TypeLits (KnownSymbol)
import System.Environment

-- an edge of the ring is represented as a tuple of two locaitons l and l' where
-- l is on the left of l'
data Edge
  = forall l l'.
    (KnownSymbol l, KnownSymbol l') =>
    Edge (Proxy l) (Proxy l')

-- a ring is a sequence of edges
type Ring = [Edge]

type Label = Int

-- ringLeader :: Ring -> Choreo (StateT Label IO) ()
ringLeader :: forall es. (Choreo :> es, State Label :> es, IOE :> es) => Ring -> Eff es ()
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

nodeA :: Proxy "A"
nodeA = Proxy

nodeB :: Proxy "B"
nodeB = Proxy

nodeC :: Proxy "C"
nodeC = Proxy

nodeD :: Proxy "D"
nodeD = Proxy

ring =
  [ Edge nodeA nodeB
  , Edge nodeB nodeC
  , Edge nodeC nodeD
  , Edge nodeD nodeA
  ]

main :: IO ()
main = do
  [loc] <- getArgs
  putStrLn "Please input a label:"
  label :: Label <- read <$> getLine
  runEff $ runStateShared label (runChoreography config (ringLeader ring) loc)
  return ()
  where
    config =
      mkHttpConfig
        [ ("A", ("localhost", 4242))
        , ("B", ("localhost", 4343))
        , ("C", ("localhost", 4444))
        , ("D", ("localhost", 4545))
        ]
