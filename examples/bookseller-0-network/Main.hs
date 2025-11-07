{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography.Network
import Choreography.Network.Http
import Data.Hashable
import Data.Singletons.TH
import Data.Time
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Party = Buyer | Seller
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

buyer :: Network Party IO ()
buyer = do
  run $ putStrLn "Enter the title of the book to buy:"
  title <- run getLine
  send title Seller
  price <- recv Seller
  if price < budget
    then do
      send True Seller
      (deliveryDate :: Day) <- recv Seller
      run $ putStrLn ("The book will be delivered on " ++ show deliveryDate)
    else do
      send False Seller
      run $ putStrLn "The book's price is out of the budget"

seller :: Network Party IO ()
seller = do
  title <- recv Buyer
  send (priceOf title) Buyer
  decision <- recv Buyer
  if decision
    then do
      send (deliveryDateOf title) Buyer
    else do
      return ()

budget :: Int
budget = 100

priceOf :: String -> Int
priceOf "Types and Programming Languages" = 80
priceOf "Homotopy Type Theory" = 120

deliveryDateOf :: String -> Day
deliveryDateOf "Types and Programming Languages" = fromGregorian 2023 12 19
deliveryDateOf "Homotopy Type Theory" = fromGregorian 2023 09 18

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "buyer" -> runNetwork cfg Buyer buyer
    "seller" -> runNetwork cfg Seller seller
  return ()
  where
    cfg =
      mkHttpConfig
        [ (Buyer, ("localhost", 4242))
        , (Seller, ("localhost", 4343))
        ]
