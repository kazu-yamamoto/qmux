{-# LANGUAGE RecordWildCards #-}

-- | QMux servers over sockets.
module Network.QMux.Socket.Server (
    ServerConfig (..),
    defaultServerConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Network.QMux
import Network.QMux.Socket.Internal
import Network.QMux.Socket.Run
import Network.Socket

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
    E.bracket (mapM listenTCP scAddresses) (mapM_ close) $ \lsocks ->
        serveSockets scStopGrace stop lsocks $ \stopping s ->
            sessionOn Server scConfig stopping s server

-- | Serving connections on a listening socket of any family until the
--   'STM' action succeeds.  The socket is the caller's to close.
runOn :: Config -> Int -> STM () -> Socket -> (Connection -> IO ()) -> IO ()
runOn conf grace stop lsock server =
    serveSockets grace stop [lsock] $ \stopping s ->
        sessionOn Server conf stopping s server
