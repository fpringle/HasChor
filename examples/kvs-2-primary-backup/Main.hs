{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography (runChoreography)
import Choreography.Choreo
import Choreography.Location hiding (unwrap)
import Choreography.Network.Http
import Data.Hashable
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Singletons.TH
import Effectful
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Party = Client | Primary | Backup
  deriving (Show, Read, Eq, Generic, Hashable)

instance FromHttpApiData Party where parseUrlPiece = defParseUrlPiece

instance ToHttpApiData Party where toUrlPiece = defToUrlPiece

genSingletons [''Party]

type State = Map String String

data Request = Put String String | Get String deriving (Show, Read)

type Response = Maybe String

-- | `readRequest` reads a request from the terminal.
readRequest :: IO Request
readRequest = do
  putStrLn "Command?"
  line <- getLine
  case parseRequest line of
    Just t -> return t
    Nothing -> putStrLn "Invalid command" >> readRequest
  where
    parseRequest :: String -> Maybe Request
    parseRequest s =
      let l = words s
      in  case l of
            ["GET", k] -> Just (Get k)
            ["PUT", k, v] -> Just (Put k v)
            _ -> Nothing

-- | `handleRequest` handle a request and returns the new the state.
handleRequest :: Request -> IORef State -> IO Response
handleRequest request stateRef = case request of
  Put key value -> do
    modifyIORef stateRef (Map.insert key value)
    return (Just value)
  Get key -> do
    state <- readIORef stateRef
    return (Map.lookup key state)

{- | `kvs` is a choreography that processes a single request located at the client and returns the response.
 If the request is a `PUT`, it will forward the request to the backup node.
-}
kvs ::
  (Choreo Party :> es, IOE :> es) =>
  Request @ 'Client ->
  (IORef State @ 'Primary, IORef State @ 'Backup) ->
  Eff es (Response @ 'Client)
kvs request (primaryStateRef, backupStateRef) = do
  -- send request to the primary node
  request' <- (SClient, request) ~> SPrimary

  -- branch on the request
  cond (SPrimary, request') \case
    -- if the request is a `PUT`, forward the request to the backup node
    Put key value -> do
      request'' <- (SPrimary, request') ~> SBackup
      ack <-
        SBackup `locally` \unwrap -> do
          liftIO $ handleRequest (unwrap request'') (unwrap backupStateRef)
      (SBackup, ack) ~> SPrimary
      return ()
    _ -> do
      return ()

  -- process request on the primary node
  response <-
    SPrimary `locally` \unwrap ->
      liftIO $ handleRequest (unwrap request') (unwrap primaryStateRef)

  -- send response to client
  (SPrimary, response) ~> SClient

{- | `mainChoreo` is a choreography that serves as the entry point of the program.
 It initializes the state and loops forever.
-}
mainChoreo :: forall es. (Choreo Party :> es, IOE :> es) => Eff es ()
mainChoreo = do
  primaryStateRef <- SPrimary `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  backupStateRef <- SBackup `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  loop (primaryStateRef, backupStateRef)
  where
    loop :: (IORef State @ 'Primary, IORef State @ 'Backup) -> Eff es ()
    loop stateRefs = do
      request <- SClient `locally` \_ -> liftIO readRequest
      response <- kvs request stateRefs
      SClient `locally` \unwrap -> do liftIO $ putStrLn ("> " ++ show (unwrap response))
      loop stateRefs

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "client" -> runEff $ runChoreography config mainChoreo Client
    "primary" -> runEff $ runChoreography config mainChoreo Primary
    "backup" -> runEff $ runChoreography config mainChoreo Backup
  return ()
  where
    config =
      mkHttpConfig
        [ (Client, ("localhost", 3000))
        , (Primary, ("localhost", 4000))
        , (Backup, ("localhost", 5000))
        ]
