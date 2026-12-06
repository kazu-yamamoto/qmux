{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | QMux servers over sockets.
module Network.QMux.Socket.Server (
    ServerConfig (..),
    defaultServerConfig,
    run,
    runOn,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (forM, forM_, void)
import Network.QMux
import Network.QMux.Socket.Internal
import Network.Socket
import System.ThreadManager

data ServerConfig = ServerConfig
    { scAddresses :: [(HostName, ServiceName)]
    , scConfig :: Config
    , scStopGrace :: Int
    -- ^ Microseconds the connections get to finish once the server stops
    }

defaultServerConfig :: ServerConfig
defaultServerConfig =
    ServerConfig
        { scAddresses = [("127.0.0.1", "4433")]
        , scConfig = defaultConfig
        , scStopGrace = 5000000
        }

-- | Serving connections over TCP on the addresses until the 'STM' action
--   succeeds.  The connections then get 'scStopGrace' to finish, told by
--   'waitServerStoppingSTM'.
run :: ServerConfig -> STM () -> (Connection -> IO ()) -> IO ()
run ServerConfig{..} stop server =
    E.bracket (mapM listening scAddresses) (mapM_ close) $ \lsocks ->
        serve scConfig scStopGrace stop lsocks server
  where
    listening (host, port) = do
        let hints = defaultHints{addrSocketType = Stream, addrFlags = [AI_PASSIVE]}
        -- getAddrInfo answers at least one or throws.
        addr : _ <- getAddrInfo (Just hints) (Just host) (Just port)
        E.bracketOnError (openSocket addr) close $ \s -> do
            setSocketOption s ReuseAddr 1
            bind s $ addrAddress addr
            listen s 1024
            return s

-- | Serving connections on a listening socket of any family until the
--   'STM' action succeeds.  The socket is the caller's to close.
runOn :: Config -> Int -> STM () -> Socket -> (Connection -> IO ()) -> IO ()
runOn conf grace stop lsock = serve conf grace stop [lsock]

serve
    :: Config -> Int -> STM () -> [Socket] -> (Connection -> IO ()) -> IO ()
serve conf grace stop lsocks server = do
    mgr <- newThreadManager
    stopGracefullyAfter mgr grace (acceptAll mgr) $ \_ -> return ()
  where
    acceptAll mgr = do
        ms <- forM lsocks $ \lsock ->
            forkManagedResult mgr "QMux acceptor" $ accepting mgr lsock
        forM_ ms $ void . atomically . waitManagedSTM
    accepting mgr lsock = do
        r <- E.try $ acceptWith lsock stop
        case r of
            -- Out of descriptors, say: a moment for some to be closed.
            Left (_ :: E.IOException) -> do
                threadDelay 100000
                accepting mgr lsock
            Right (Left ()) -> return ()
            Right (Right (s, _)) -> do
                forkManaged mgr "QMux connection" $ connection mgr s
                accepting mgr lsock
    -- What the application ended with is its own business; only being
    -- stopped goes on.
    connection mgr s =
        sessionOn Server conf (waitStoppingSTM mgr) s server
            `E.catch` \(e :: E.SomeException) ->
                case E.fromException e of
                    Just (E.SomeAsyncException _) -> E.throwIO e
                    Nothing -> return ()
