{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Choreography (runChoreography)
import Choreography.Choreo
import Choreography.Location hiding (unwrap)
import Choreography.Network.Http
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy
import Effectful
import System.Environment

client :: Proxy "client"
client = Proxy

primary :: Proxy "primary"
primary = Proxy

backup :: Proxy "backup"
backup = Proxy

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
  (Choreo :> es, IOE :> es) =>
  Request @ "client" ->
  (IORef State @ "primary", IORef State @ "backup") ->
  Eff es (Response @ "client")
kvs request (primaryStateRef, backupStateRef) = do
  -- send request to the primary node
  request' <- (client, request) ~> primary

  -- branch on the request
  cond (primary, request') \case
    -- if the request is a `PUT`, forward the request to the backup node
    Put key value -> do
      request'' <- (primary, request') ~> backup
      ack <-
        backup `locally` \unwrap -> do
          liftIO $ handleRequest (unwrap request'') (unwrap backupStateRef)
      (backup, ack) ~> primary
      return ()
    _ -> do
      return ()

  -- process request on the primary node
  response <-
    primary `locally` \unwrap ->
      liftIO $ handleRequest (unwrap request') (unwrap primaryStateRef)

  -- send response to client
  (primary, response) ~> client

{- | `mainChoreo` is a choreography that serves as the entry point of the program.
 It initializes the state and loops forever.
-}
mainChoreo :: forall es. (Choreo :> es, IOE :> es) => Eff es ()
mainChoreo = do
  primaryStateRef <- primary `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  backupStateRef <- backup `locally` \_ -> liftIO $ newIORef (Map.empty :: State)
  loop (primaryStateRef, backupStateRef)
  where
    loop :: (IORef State @ "primary", IORef State @ "backup") -> Eff es ()
    loop stateRefs = do
      request <- client `locally` \_ -> liftIO readRequest
      response <- kvs request stateRefs
      client `locally` \unwrap -> do liftIO $ putStrLn ("> " ++ show (unwrap response))
      loop stateRefs

main :: IO ()
main = do
  [loc] <- getArgs
  case loc of
    "client" -> runEff $ runChoreography config mainChoreo "client"
    "primary" -> runEff $ runChoreography config mainChoreo "primary"
    "backup" -> runEff $ runChoreography config mainChoreo "backup"
  return ()
  where
    config =
      mkHttpConfig
        [ ("client", ("localhost", 3000))
        , ("primary", ("localhost", 4000))
        , ("backup", ("localhost", 5000))
        ]
