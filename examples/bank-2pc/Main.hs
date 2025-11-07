{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography.Choreo
import Choreography.Location hiding (unwrap)
import Choreography.Network.Http
import Data.Hashable
import Data.List.Split (splitOn)
import Data.Maybe (mapMaybe)
import Data.Singletons.TH
import GHC.Generics
import Text.Read (readMaybe)
import Web.HttpApiData

data Party = Client | Coordinator | Alice | Bob
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

type State = (Int @ 'Alice, Int @ 'Bob)

type Action = (String, Int)

type Transaction = [Action]

{- | `validate` checks if a transaction can be executed while keeping balance >= 0
 returns if the transaction satisfies the property and the balance after the transaction
-}
validate :: String -> Int -> Transaction -> (Bool, Int)
validate name balance tx = foldl (\(valid, i) (_, amount) -> (let next = i + amount in (valid && next >= 0, next))) (True, balance) actions
  where
    actions = filter (\(n, _) -> n == name) tx

-- | `parse` converts the user input into a transaction
parse :: String -> Transaction
parse s = tx
  where
    t = splitOn ";" s
    f :: String -> Maybe Action
    f l = do
      [target, amountStr] <- return $ words l
      amount <- readMaybe amountStr :: Maybe Int
      target' <- if target == "alice" || target == "bob" then Just target else Nothing
      return (target', amount)
    tx = mapMaybe f t

{- | `handleTransaction` is a choreography that handles a transaction.
 Given the current state and a transaction, it will first ask alice and bob to vote,
 then it will decide whether to commit the transaction or not.
 If the transaction is committed, it will update the state.
 Otherwise, it will keep the state unchanged.
-}
handleTransaction :: State -> Transaction @ 'Coordinator -> Choreo Party IO (Bool @ 'Coordinator, State)
handleTransaction (aliceBalance, bobBalance) tx = do
  -- Voting Phase
  txa <- (SCoordinator, tx) ~> SAlice
  voteAlice <- (SAlice, \unwrap -> do { return $ fst $ validate "alice" (unwrap aliceBalance) (unwrap txa) }) ~~> SCoordinator
  txb <- (SCoordinator, tx) ~> SBob
  voteBob <- (SBob, \unwrap -> do { return $ fst $ validate "bob" (unwrap bobBalance) (unwrap txb) }) ~~> SCoordinator

  -- Check if the transaction can be committed
  canCommit <- SCoordinator `locally` \unwrap -> do return $ unwrap voteAlice && unwrap voteBob

  -- Commit Phase
  cond (SCoordinator, canCommit) \case
    True -> do
      aliceBalance' <- SAlice `locally` \unwrap -> do return $ snd $ validate "alice" (unwrap aliceBalance) (unwrap txa)
      bobBalance' <- SBob `locally` \unwrap -> do return $ snd $ validate "bob" (unwrap bobBalance) (unwrap txb)
      return (canCommit, (aliceBalance', bobBalance'))
    False -> do
      return (canCommit, (aliceBalance, bobBalance))

-- | `bank` loops forever and handles transactions.
bank :: State -> Choreo Party IO ()
bank state = do
  SClient `locally` \_ -> do
    putStrLn "Command? (alice|bob {amount};)+"
  tx <- (SClient, \_ -> do { parse <$> getLine }) ~~> SCoordinator
  (committed, state') <- handleTransaction state tx
  committed' <- (SCoordinator, committed) ~> SClient
  SClient `locally` \unwrap -> do
    putStrLn if unwrap committed' then "Committed" else "Not committed"
  SAlice `locally` \unwrap -> do putStrLn ("Alice's balance: " ++ show (unwrap (fst state')))
  SBob `locally` \unwrap -> do putStrLn ("Bob's balance: " ++ show (unwrap (snd state')))
  bank state' -- repeat
  return ()

-- | `startBank` is a choreography that initializes the states and starts the bank application.
startBank :: Choreo Party IO ()
startBank = do
  aliceBalance <- SAlice `locally` \_ -> do return 0
  bobBalance <- SBob `locally` \_ -> do return 0
  bank (aliceBalance, bobBalance)

main :: IO ()
main = do
  runChoreo startBank
