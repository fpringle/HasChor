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

{- | ReplicationStrategy specifies how a request should be handled on possibly replicated servers
 `a` is a type that represent states across locations
-}
type ReplicationStrategy es a =
  Request @ 'Primary -> a -> Eff es (Response @ 'Primary)

-- | `nullReplicationStrategy` is a replication strategy that does not replicate the state.
nullReplicationStrategy :: (Choreo Party :> es, IOE :> es) => ReplicationStrategy es (IORef State @ 'Primary)
nullReplicationStrategy request stateRef = do
  SPrimary `locally` \unwrap ->
    liftIO $ handleRequest (unwrap request) (unwrap stateRef)

-- | `primaryBackupReplicationStrategy` is a replication strategy that replicates the state to a backup server.
primaryBackupReplicationStrategy ::
  (Choreo Party :> es, IOE :> es) => ReplicationStrategy es (IORef State @ 'Primary, IORef State @ 'Backup)
primaryBackupReplicationStrategy request (primaryStateRef, backupStateRef) = do
  -- relay request to backup if it is mutating (= PUT)
  cond (SPrimary, request) \case
    Put _ _ -> do
      request' <- (SPrimary, request) ~> SBackup
      ( SBackup
        , \unwrap ->
            liftIO $ handleRequest (unwrap request') (unwrap backupStateRef)
        )
        ~~> SPrimary
      return ()
    _ -> do
      return ()

  -- process request on primary
  SPrimary `locally` \unwrap ->
    liftIO $ handleRequest (unwrap request) (unwrap primaryStateRef)

{- | `kvs` is a choreography that processes a single request at the client and returns the response.
 It uses the provided replication strategy to handle the request.
-}
kvs ::
  forall a es.
  (Choreo Party :> es) =>
  Request @ 'Client ->
  a ->
  ReplicationStrategy es a ->
  Eff es (Response @ 'Client)
kvs request stateRefs replicationStrategy = do
  request' <- (SClient, request) ~> SPrimary

  -- call the provided replication strategy
  response <- replicationStrategy request' stateRefs

  -- send response to client
  (SPrimary, response) ~> SClient

-- | `nullReplicationChoreo` is a choreography that uses `nullReplicationStrategy`.
nullReplicationChoreo :: forall es. (Choreo Party :> es, IOE :> es) => Eff es ()
nullReplicationChoreo = do
  stateRef <- SPrimary `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  loop stateRef
  where
    loop :: IORef State @ 'Primary -> Eff es ()
    loop stateRef = do
      request <- SClient `locally` \_ -> liftIO readRequest
      response <- kvs request stateRef nullReplicationStrategy
      SClient `locally` \unwrap -> do liftIO $ print (unwrap response)
      loop stateRef

-- | `primaryBackupChoreo` is a choreography that uses `primaryBackupReplicationStrategy`.
primaryBackupChoreo :: forall es. (Choreo Party :> es, IOE :> es) => Eff es ()
primaryBackupChoreo = do
  primaryStateRef <- SPrimary `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  backupStateRef <- SBackup `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  loop (primaryStateRef, backupStateRef)
  where
    loop :: (IORef State @ 'Primary, IORef State @ 'Backup) -> Eff es ()
    loop stateRefs = do
      request <- SClient `locally` \_ -> liftIO readRequest
      response <- kvs request stateRefs primaryBackupReplicationStrategy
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
    mainChoreo = primaryBackupChoreo -- or `nullReplicationChoreo`
    config =
      mkHttpConfig
        [ (Client, ("localhost", 3000))
        , (Primary, ("localhost", 4000))
        , (Backup, ("localhost", 5000))
        ]
