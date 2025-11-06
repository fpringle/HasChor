{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE UndecidableInstances #-}

{- | This module implments the HTTP message transport backend for the `Network`
 monad.
-}
module Choreography.Network.Http where

import Choreography.Location
import Choreography.Network hiding (run)
import Control.Concurrent
import Control.Monad
import Control.Monad.IO.Class
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.HashMap.Strict (HashMap, (!))
import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.Singletons
import Data.Text qualified as T
import Data.Typeable
import Effectful
import Effectful.Dispatch.Dynamic hiding (send)
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.Wai.Handler.Warp (run)
import Servant.API hiding (Host, (:>))
import Servant.API qualified as S
import Servant.Client (BaseUrl (..), ClientM, Scheme (..), client, mkClientEnv, runClientM)
import Servant.Server (Handler, Server, serve)
import Text.Read (readEither)

-- * Servant API

type API k = "send" S.:> Capture "from" (LocTm k) S.:> ReqBody '[PlainText] String S.:> PostNoContent

-- * Http configuration

{- | The HTTP backend configuration specifies how locations are mapped to
 network hosts and ports.
-}
newtype HttpConfig k = HttpConfig
  { locToUrl :: HashMap (LocTm k) BaseUrl
  }

type Host = String

type Port = Int

{- | Create a HTTP backend configuration from a association list that maps
 locations to network hosts and ports.
-}
mkHttpConfig :: Hashable (Demote k) => [(LocTm k, (Host, Port))] -> HttpConfig k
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

locs :: HttpConfig k -> [LocTm k]
locs = HashMap.keys . locToUrl

-- * Receiving channels

type RecvChans k = HashMap (LocTm k) (Chan String)

mkRecvChans :: forall k. Hashable (Demote k) => HttpConfig k -> IO (RecvChans k)
mkRecvChans cfg = foldM f HashMap.empty (locs cfg)
  where
    f ::
      HashMap (LocTm k) (Chan String) ->
      LocTm k ->
      IO (HashMap (LocTm k) (Chan String))
    f hm l = do
      c <- newChan
      return $ HashMap.insert l c hm

-- * HTTP backend

runNetworkHttp ::
  forall k es a.
  ( IOE :> es
  , Hashable (Demote k)
  , FromHttpApiData (Demote k)
  , ToHttpApiData (Demote k)
  , Typeable (Demote k)
  ) =>
  HttpConfig k ->
  LocTm k ->
  Eff (Network k : es) a ->
  Eff es a
runNetworkHttp cfg self prog = do
  mgr <- liftIO $ newManager defaultManagerSettings
  chans <- liftIO $ mkRecvChans cfg
  recvT <- liftIO $ forkIO (recvThread chans)
  result <- runNetworkMain mgr chans prog
  liftIO $ threadDelay 1000000 -- wait until all outstanding requests to be completed
  liftIO $ killThread recvT
  return result
  where
    runNetworkMain :: (IOE :> es') => Manager -> RecvChans k -> Eff (Network k : es') b -> Eff es' b
    runNetworkMain mgr chans = interpret $ \env -> \case
      Run m -> localSeqUnlift env $ \unlift -> unlift m
      Send a l -> liftIO $ do
        res <- runClientM (send' self $ show a) (mkClientEnv mgr (locToUrl cfg ! l))
        case res of
          Left err -> putStrLn $ "Error : " ++ show err
          Right _ -> return ()
      Recv l -> liftIO $ read <$> readChan (chans ! l)
      BCast a -> runNetworkMain mgr chans $ traverse_ (send a) (locs cfg)

    api :: Proxy (API k)
    api = Proxy

    send' :: LocTm k -> String -> ClientM NoContent
    send' = client api

    server :: RecvChans k -> Server (API k)
    server chans = handler
      where
        handler :: LocTm k -> String -> Handler NoContent
        handler rmt msg = do
          liftIO $ writeChan (chans ! rmt) msg
          return NoContent

    recvThread :: RecvChans k -> IO ()
    recvThread chans = run (baseUrlPort $ locToUrl cfg ! self) (serve api $ server chans)

instance
  ( Hashable (Demote k)
  , FromHttpApiData (Demote k)
  , ToHttpApiData (Demote k)
  , Typeable (Demote k)
  ) =>
  Backend k (HttpConfig k)
  where
  runNetwork = runNetworkHttp

-- | For easy implementation of 'ToHttpApiData'.
defToUrlPiece :: Show l => l -> T.Text
defToUrlPiece = T.pack . show

-- | For easy implementation of 'FromHttpApiData'.
defParseUrlPiece :: Read l => T.Text -> Either T.Text l
defParseUrlPiece = first T.pack . readEither . T.unpack
