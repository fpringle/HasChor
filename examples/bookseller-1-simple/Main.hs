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

data Party = Buyer | Seller
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

-- | `bookseller` is a choreography that implements the bookseller protocol.
bookseller :: (Choreo Party :> es, IOE :> es) => Eff es (Maybe Day @ 'Buyer)
bookseller = do
  -- the buyer node prompts the user to enter the title of the book to buy
  title <-
    SBuyer `locally` \_ -> do
      liftIO $ putStrLn "Enter the title of the book to buy"
      liftIO getLine
  -- the buyer sends the title to the seller
  title' <- (SBuyer, title) ~> SSeller

  -- the seller checks the price of the book
  price <- SSeller `locally` \un -> return $ priceOf (un title')
  -- the seller sends back the price of the book to the buyer
  price' <- (SSeller, price) ~> SBuyer

  -- the buyer decides whether to buy the book or not
  decision <- SBuyer `locally` \un -> return $ un price' < budget

  -- if the buyer decides to buy the book, the seller sends the delivery date to the buyer
  cond (SBuyer, decision) \case
    True -> do
      deliveryDate <- SSeller `locally` \un -> return $ deliveryDateOf (un title')
      deliveryDate' <- (SSeller, deliveryDate) ~> SBuyer

      SBuyer `locally` \un -> do
        liftIO . putStrLn $ "The book will be delivered on " ++ show (un deliveryDate')
        return $ Just (un deliveryDate')
    False -> do
      SBuyer `locally` \_ -> do
        liftIO $ putStrLn "The book's price is out of the budget"
        return Nothing

-- `bookseller'` is a simplified version of `bookseller` that utilizes `~~>`
bookseller' :: (Choreo Party :> es, IOE :> es) => Eff es (Maybe Day @ 'Buyer)
bookseller' = do
  title <-
    ( SBuyer
      , \_ -> do
          liftIO $ putStrLn "Enter the title of the book to buy"
          liftIO getLine
      )
      ~~> SSeller

  price <- (SSeller, \un -> return $ priceOf (un title)) ~~> SBuyer

  cond' (SBuyer, \un -> return $ un price < budget) \case
    True -> do
      deliveryDate <- (SSeller, \un -> return $ deliveryDateOf (un title)) ~~> SBuyer

      SBuyer `locally` \un -> do
        liftIO . putStrLn $ "The book will be delivered on " ++ show (un deliveryDate)
        return $ Just (un deliveryDate)
    False -> do
      SBuyer `locally` \_ -> do
        liftIO $ putStrLn "The book's price is out of the budget"
        return Nothing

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
    "buyer" -> runEff $ runChoreography @Party cfg bookseller' Buyer
    "seller" -> runEff $ runChoreography cfg bookseller' Seller
  return ()
  where
    cfg =
      mkHttpConfig
        [ (Buyer, ("localhost", 4242))
        , (Seller, ("localhost", 4343))
        ]
