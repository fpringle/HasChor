module Main where

import Choreography.Network
import Choreography.Network.Http
import Data.Time
import Effectful
import System.Environment

buyer :: (Network :> es, IOE :> es) => Eff es ()
buyer = do
  run $ liftIO $ putStrLn "Enter the title of the book to buy:"
  title <- run $ liftIO getLine
  send title "seller"
  price <- recv "seller"
  if price < budget
    then do
      send True "seller"
      (deliveryDate :: Day) <- recv "seller"
      run $ liftIO $ putStrLn ("The book will be delivered on " ++ show deliveryDate)
    else do
      send False "seller"
      run $ liftIO $ putStrLn "The book's price is out of the budget"

seller :: (Network :> es) => Eff es ()
seller = do
  title <- recv "buyer"
  send (priceOf title) "buyer"
  decision <- recv "buyer"
  if decision
    then do
      send (deliveryDateOf title) "buyer"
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
    "buyer" -> runEff $ runNetwork cfg "buyer" buyer
    "seller" -> runEff $ runNetwork cfg "seller" seller
  return ()
  where
    cfg =
      mkHttpConfig
        [ ("buyer", ("localhost", 4242))
        , ("seller", ("localhost", 4343))
        ]
