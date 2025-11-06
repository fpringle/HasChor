{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Data.Hashable
import Data.Singletons.TH
import Effectful
import GHC.Generics
import System.Environment
import System.Random
import Web.HttpApiData

data Worker = Alice | Bob
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Worker where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Worker where toUrlPiece = defToUrlPiece

genSingletons [''Worker]

-- helper functions around prime number
-- https://nulldereference.wordpress.com/2012/02/04/generating-prime-numbers-with-haskell/
divisors :: Integer -> [Integer]
divisors 1 = [1]
divisors x = 1 : [y | y <- [2 .. (x `div` 2)], x `mod` y == 0] ++ [x]

isPrime :: Integer -> Bool
isPrime x = divisors x == [1, x]

primeNums :: [Integer]
primeNums = [x | x <- [2 ..], isPrime x]

diffieHellman :: (Choreo Worker :> es, IOE :> es) => Eff es (Integer @ 'Alice, Integer @ 'Bob)
diffieHellman = do
  -- wait for alice to initiate the process
  SAlice `locally` \_ -> do
    liftIO $ putStrLn "enter to start key exchange..."
    liftIO getLine
  SBob `locally` \_ -> do
    liftIO $ putStrLn "waiting for alice to initiate key exchange"

  -- alice picks p and g and sends them to bob
  pa <-
    SAlice `locally` \_ -> do
      x <- randomRIO (200, 1000 :: Int)
      return $ primeNums !! x
  pb <- (SAlice, pa) ~> SBob
  ga <- SAlice `locally` \unwrap -> do randomRIO (10, unwrap pa)
  gb <- (SAlice, ga) ~> SBob

  -- alice and bob select secrets
  a <- SAlice `locally` \_ -> do randomRIO (200, 1000 :: Integer)
  b <- SBob `locally` \_ -> do randomRIO (200, 1000 :: Integer)

  -- alice and bob computes numbers that they exchange
  a' <- SAlice `locally` \unwrap -> do return $ unwrap ga ^ unwrap a `mod` unwrap pa
  b' <- SBob `locally` \unwrap -> do return $ unwrap gb ^ unwrap b `mod` unwrap pb

  -- exchange numbers
  a'' <- (SAlice, a') ~> SBob
  b'' <- (SBob, b') ~> SAlice

  -- compute shared key
  s1 <-
    SAlice `locally` \unwrap ->
      let s = unwrap b'' ^ unwrap a `mod` unwrap pa
      in  do
            liftIO $ putStrLn ("alice's shared key: " ++ show s)
            return s
  s2 <-
    SBob `locally` \unwrap ->
      let s = unwrap a'' ^ unwrap b `mod` unwrap pb
      in  do
            liftIO $ putStrLn ("bob's shared key: " ++ show s)
            return s
  return (s1, s2)

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "alice" -> runEff $ runChoreography config diffieHellman Alice
    "bob" -> runEff $ runChoreography config diffieHellman Bob
  return ()
  where
    config =
      mkHttpConfig
        [ (Alice, ("localhost", 5000))
        , (Bob, ("localhost", 5001))
        ]
