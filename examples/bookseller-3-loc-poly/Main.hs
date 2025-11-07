{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Data.Hashable
import Data.Proxy
import Data.Singletons
import Data.Singletons.TH
import Data.Time
import GHC.Generics
import GHC.TypeLits
import System.Environment
import Web.HttpApiData

data Party = Buyer | Seller
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

{- | `bookseller` is a choreography that implements the bookseller protocol.
 This version takes the name of the buyer as a parameter (`someBuyer`).
-}
bookseller :: SParty a -> Choreo Party IO (Maybe Day @ a)
bookseller someBuyer = do
  -- the buyer reads the title of the book and sends it to the seller
  title <-
    ( SBuyer
      , \_ -> do
          putStrLn "Enter the title of the book to buy"
          getLine
      )
      ~~> SSeller

  -- the seller checks the price of the book and sends it to the buyer
  price <- (SSeller, \un -> return $ priceOf (un title)) ~~> someBuyer

  cond' (someBuyer, \un -> return $ un price < budget) \case
    True -> do
      deliveryDate <- (SSeller, \un -> return $ deliveryDateOf (un title)) ~~> someBuyer

      someBuyer `locally` \un -> do
        putStrLn $ "The book will be delivered on " ++ show (un deliveryDate)
        return $ Just (un deliveryDate)
    False -> do
      someBuyer `locally` \_ -> do
        putStrLn "The book's price is out of the budget"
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
    "buyer" -> runChoreography cfg choreo Buyer
    "seller" -> runChoreography cfg choreo Seller
  return ()
  where
    choreo = bookseller SBuyer

    cfg =
      mkHttpConfig
        [ (Buyer, ("localhost", 4242))
        , (Seller, ("localhost", 4343))
        ]
