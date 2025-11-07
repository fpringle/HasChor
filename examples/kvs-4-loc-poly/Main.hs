{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Choreography
import Data.Hashable
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Singletons.TH
import GHC.Generics
import System.Environment
import Web.HttpApiData

data Party = Client | Primary | Backup1 | Backup2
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
type ReplicationStrategy a = Request @ 'Primary -> a -> Choreo Party IO (Response @ 'Primary)

-- | `nullReplicationStrategy` is a replication strategy that does not replicate the state.
nullReplicationStrategy :: ReplicationStrategy (IORef State @ 'Primary)
nullReplicationStrategy request stateRef = do
  SPrimary `locally` \unwrap -> case unwrap request of
    Put key value -> do
      modifyIORef (unwrap stateRef) (Map.insert key value)
      return (Just value)
    Get key -> do
      state <- readIORef (unwrap stateRef)
      return (Map.lookup key state)

-- | `doBackup` relays a mutating request to a backup location.
doBackup ::
  SParty a ->
  SParty b ->
  Request @ a ->
  IORef State @ b ->
  Choreo Party IO ()
doBackup locA locB request stateRef = do
  cond (locA, request) \case
    Put _ _ -> do
      request' <- (locA, request) ~> locB
      (locB, \unwrap -> handleRequest (unwrap request') (unwrap stateRef))
        ~~> locA
      return ()
    _ -> do
      return ()

-- | `primaryBackupReplicationStrategy` is a replication strategy that replicates the state to a backup server.
primaryBackupReplicationStrategy :: ReplicationStrategy (IORef State @ 'Primary, IORef State @ 'Backup1)
primaryBackupReplicationStrategy request (primaryStateRef, backupStateRef) = do
  -- relay request to backup if it is mutating (= PUT)
  doBackup SPrimary SBackup1 request backupStateRef

  -- process request on primary
  SPrimary `locally` \unwrap -> handleRequest (unwrap request) (unwrap primaryStateRef)

-- | `doubleBackupReplicationStrategy` is a replication strategy that replicates the state to two backup servers.
doubleBackupReplicationStrategy ::
  ReplicationStrategy
    (IORef State @ 'Primary, IORef State @ 'Backup1, IORef State @ 'Backup2)
doubleBackupReplicationStrategy
  request
  (primaryStateRef, backup1StateRef, backup2StateRef) = do
    -- relay to two backup locations
    doBackup SPrimary SBackup1 request backup1StateRef
    doBackup SPrimary SBackup2 request backup2StateRef

    -- process request on primary
    SPrimary `locally` \unwrap ->
      handleRequest (unwrap request) (unwrap primaryStateRef)

{- | `kvs` is a choreography that processes a single request at the client and returns the response.
 It uses the provided replication strategy to handle the request.
-}
kvs :: Request @ 'Client -> a -> ReplicationStrategy a -> Choreo Party IO (Response @ 'Client)
kvs request stateRefs replicationStrategy = do
  request' <- (SClient, request) ~> SPrimary

  -- call the provided replication strategy
  response <- replicationStrategy request' stateRefs

  -- send response to client
  (SPrimary, response) ~> SClient

-- | `nullReplicationChoreo` is a choreography that uses `nullReplicationStrategy`.
nullReplicationChoreo :: Choreo Party IO ()
nullReplicationChoreo = do
  stateRef <- SPrimary `locally` \_ -> newIORef (Map.empty :: State)
  loop stateRef
  where
    loop :: IORef State @ 'Primary -> Choreo Party IO ()
    loop stateRef = do
      request <- SClient `locally` const readRequest
      response <- kvs request stateRef nullReplicationStrategy
      SClient `locally` \unwrap -> do print (unwrap response)
      loop stateRef

-- | `primaryBackupChoreo` is a choreography that uses `primaryBackupReplicationStrategy`.
primaryBackupChoreo :: Choreo Party IO ()
primaryBackupChoreo = do
  primaryStateRef <- SPrimary `locally` \_ -> newIORef (Map.empty :: State)
  backupStateRef <- SBackup1 `locally` \_ -> newIORef (Map.empty :: State)
  loop (primaryStateRef, backupStateRef)
  where
    loop :: (IORef State @ 'Primary, IORef State @ 'Backup1) -> Choreo Party IO ()
    loop stateRefs = do
      request <- SClient `locally` const readRequest
      response <- kvs request stateRefs primaryBackupReplicationStrategy
      SClient `locally` \unwrap -> do print (unwrap response)
      loop stateRefs

-- | `doubleBackupChoreo` is a choreography that uses `doubleBackupReplicationStrategy`.
doubleBackupChoreo :: Choreo Party IO ()
doubleBackupChoreo = do
  primaryStateRef <- SPrimary `locally` \_ -> newIORef (Map.empty :: State)
  backup1StateRef <- SBackup1 `locally` \_ -> newIORef (Map.empty :: State)
  backup2StateRef <- SBackup2 `locally` \_ -> newIORef (Map.empty :: State)
  loop (primaryStateRef, backup1StateRef, backup2StateRef)
  where
    loop :: (IORef State @ 'Primary, IORef State @ 'Backup1, IORef State @ 'Backup2) -> Choreo Party IO ()
    loop stateRefs = do
      request <- SClient `locally` const readRequest
      response <- kvs request stateRefs doubleBackupReplicationStrategy
      SClient `locally` \unwrap -> do putStrLn ("> " ++ show (unwrap response))
      loop stateRefs

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "client" -> runChoreography config primaryBackupChoreo Client
    "primary" -> runChoreography config primaryBackupChoreo Primary
    "backup1" -> runChoreography config primaryBackupChoreo Backup1
    "backup2" -> runChoreography config primaryBackupChoreo Backup2
  return ()
  where
    config =
      mkHttpConfig
        [ (Client, ("localhost", 3000))
        , (Primary, ("localhost", 4000))
        , (Backup1, ("localhost", 5000))
        , (Backup2, ("localhost", 6000))
        ]
