{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Data.Hashable
import Data.Singletons.TH
import Data.Time
import Effectful
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Party = Buyer | Seller | Buyer2
  deriving (Show, Read, Eq, Generic, Hashable)

genSingletons [''Party]

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

{- | `bookseller` is a choreography that implements the bookseller protocol.
 This version takes a choreography `mkDecision` that implements the decision making process.
-}
bookseller :: (Choreo Party :> es, IOE :> es) => (Int @ 'Buyer -> Eff es (Bool @ 'Buyer)) -> Eff es (Maybe Day @ 'Buyer)
bookseller mkDecision = do
  -- the buyer reads the title of the book and sends it to the seller
  title <-
    ( SBuyer
      , \_ -> do
          liftIO $ putStrLn "Enter the title of the book to buy"
          liftIO getLine
      )
      ~~> SSeller

  -- the seller checks the price of the book and sends it to the buyer
  price <- (SSeller, \un -> return $ priceOf (un title)) ~~> SBuyer

  -- the buyer makes a decision using the `mkDecision` choreography
  decision <- mkDecision price

  -- if the buyer decides to buy the book, the seller sends the delivery date to the buyer
  cond (SBuyer, decision) \case
    True -> do
      deliveryDate <- (SSeller, \un -> return $ deliveryDateOf (un title)) ~~> SBuyer

      SBuyer `locally` \un -> do
        liftIO $ putStrLn $ "The book will be delivered on " ++ show (un deliveryDate)
        return $ Just (un deliveryDate)
    False -> do
      SBuyer `locally` \_ -> do
        liftIO $ putStrLn "The book's price is out of the budget"
        return Nothing

-- | `mkDecision1` checks if buyer's budget is greater than the price of the book
mkDecision1 :: (Choreo Party :> es) => Int @ 'Buyer -> Eff es (Bool @ 'Buyer)
mkDecision1 price = do
  SBuyer `locally` \un -> return $ un price < budget

{- | `mkDecision2` asks buyer2 how much they're willing to contribute and checks
 if the buyer's budget is greater than the price of the book minus buyer2's contribution
-}
mkDecision2 :: (Choreo Party :> es, IOE :> es) => Int @ 'Buyer -> Eff es (Bool @ 'Buyer)
mkDecision2 price = do
  contrib <-
    ( SBuyer2
      , \_ -> do
          liftIO $ putStrLn "How much you're willing to contribute?"
          read <$> liftIO getLine
      )
      ~~> SBuyer
  SBuyer `locally` \un -> return $ un price - un contrib <= budget

budget :: Int
budget = 100

priceOf :: String -> Int
priceOf "Types and Programming Languages" = 80
priceOf "Homotopy Type Theory" = 120

deliveryDateOf :: String -> Day
deliveryDateOf "Types and Programming Languages" = fromGregorian 2022 12 19
deliveryDateOf "Homotopy Type Theory" = fromGregorian 2023 01 01

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "buyer" -> runEff $ runChoreography cfg choreo Buyer
    "seller" -> runEff $ runChoreography cfg choreo Seller
    "buyer2" -> runEff $ runChoreography cfg choreo Buyer2
  return ()
  where
    choreo = bookseller mkDecision2

    cfg =
      mkHttpConfig
        [ (Buyer, ("localhost", 4242))
        , (Seller, ("localhost", 4343))
        , (Buyer2, ("localhost", 4444))
        ]
