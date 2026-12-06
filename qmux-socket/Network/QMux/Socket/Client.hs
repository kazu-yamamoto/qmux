{-# LANGUAGE RecordWildCards #-}

-- | QMux clients over sockets.
module Network.QMux.Socket.Client (
    ClientConfig (..),
    defaultClientConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import Network.QMux
import Network.QMux.Socket.Internal
import Network.QMux.Socket.Run
import Network.Socket

data ClientConfig = ClientConfig
    { ccServerName :: HostName
    , ccPortName :: ServiceName
    , ccConfig :: Config
    , ccConnectTimeout :: Int
    -- ^ Microseconds to connect in; 0 or less for no limit
    }

defaultClientConfig :: ClientConfig
defaultClientConfig =
    ClientConfig
        { ccServerName = "127.0.0.1"
        , ccPortName = "4433"
        , ccConfig = defaultConfig
        , ccConnectTimeout = 10000000
        }

-- | Connecting to the server over TCP and running the client on the
--   connection.  The addresses of the server are tried in turn.
run :: ClientConfig -> (Connection -> IO a) -> IO a
run ClientConfig{..} client = do
    s <- connectTCP ccServerName ccPortName ccConnectTimeout
    runOn ccConfig s client

-- | Running the client on a connected socket of any family, which is
--   closed when the client is done.
runOn :: Config -> Socket -> (Connection -> IO a) -> IO a
runOn conf = sessionOn Client conf retry
