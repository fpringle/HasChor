{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

{- | This module implments the HTTP message transport backend for the `Network`
 monad.
-}
module Choreography.Network.Http where

import Choreography.Location
import Choreography.Network hiding (run)
import Control.Concurrent
import Control.Monad
import Control.Monad.IO.Class
import Data.Foldable (traverse_)
import Data.HashMap.Strict (HashMap, (!))
import Data.HashMap.Strict qualified as HashMap
import Data.Proxy (Proxy (..))
import Effectful
import Effectful.Dispatch.Dynamic hiding (send)
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.Wai.Handler.Warp (run)
import Servant.API hiding (Host, (:>))
import Servant.API qualified as S
import Servant.Client (BaseUrl (..), ClientM, Scheme (..), client, mkClientEnv, runClientM)
import Servant.Server (Handler, Server, serve)

-- * Servant API

type API = "send" S.:> Capture "from" LocTm S.:> ReqBody '[PlainText] String S.:> PostNoContent

-- * Http configuration

{- | The HTTP backend configuration specifies how locations are mapped to
 network hosts and ports.
-}
newtype HttpConfig = HttpConfig
  { locToUrl :: HashMap LocTm BaseUrl
  }

type Host = String

type Port = Int

{- | Create a HTTP backend configuration from a association list that maps
 locations to network hosts and ports.
-}
mkHttpConfig :: [(LocTm, (Host, Port))] -> HttpConfig
mkHttpConfig = HttpConfig . HashMap.fromList . fmap (fmap f)
  where
    f :: (Host, Port) -> BaseUrl
    f (host, port) =
      BaseUrl
        { baseUrlScheme = Http
        , baseUrlHost = host
        , baseUrlPort = port
        , baseUrlPath = ""
        }

locs :: HttpConfig -> [LocTm]
locs = HashMap.keys . locToUrl

-- * Receiving channels

type RecvChans = HashMap LocTm (Chan String)

mkRecvChans :: HttpConfig -> IO RecvChans
mkRecvChans cfg = foldM f HashMap.empty (locs cfg)
  where
    f ::
      HashMap LocTm (Chan String) ->
      LocTm ->
      IO (HashMap LocTm (Chan String))
    f hm l = do
      c <- newChan
      return $ HashMap.insert l c hm

-- * HTTP backend

runNetworkHttp :: (IOE :> es) => HttpConfig -> LocTm -> Eff (Network : es) a -> Eff es a
runNetworkHttp cfg self prog = do
  mgr <- liftIO $ newManager defaultManagerSettings
  chans <- liftIO $ mkRecvChans cfg
  recvT <- liftIO $ forkIO (recvThread chans)
  result <- runNetworkMain mgr chans prog
  liftIO $ threadDelay 1000000 -- wait until all outstanding requests to be completed
  liftIO $ killThread recvT
  return result
  where
    runNetworkMain :: (IOE :> es') => Manager -> RecvChans -> Eff (Network : es') b -> Eff es' b
    runNetworkMain mgr chans = interpret $ \env -> \case
      Run m -> localSeqUnlift env $ \unlift -> unlift m
      Send a l -> liftIO $ do
        res <- runClientM (send' self $ show a) (mkClientEnv mgr (locToUrl cfg ! l))
        case res of
          Left err -> putStrLn $ "Error : " ++ show err
          Right _ -> return ()
      Recv l -> liftIO $ read <$> readChan (chans ! l)
      BCast a -> runNetworkMain mgr chans $ traverse_ (send a) (locs cfg)

    api :: Proxy API
    api = Proxy

    send' :: LocTm -> String -> ClientM NoContent
    send' = client api

    server :: RecvChans -> Server API
    server chans = handler
      where
        handler :: LocTm -> String -> Handler NoContent
        handler rmt msg = do
          liftIO $ writeChan (chans ! rmt) msg
          return NoContent

    recvThread :: RecvChans -> IO ()
    recvThread chans = run (baseUrlPort $ locToUrl cfg ! self) (serve api $ server chans)

instance Backend HttpConfig where
  runNetwork = runNetworkHttp
