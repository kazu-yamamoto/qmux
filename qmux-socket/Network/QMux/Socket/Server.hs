{-# LANGUAGE RecordWildCards #-}

-- | QMux servers over sockets: TCP here, and any family with 'runOn'.
--   An echo server for the client in "Network.QMux.Socket.Client":
--
-- > import Control.Concurrent.STM
-- > import Network.QMux.Socket
-- > import qualified Network.QMux.Socket.Server as S
-- >
-- > main :: IO ()
-- > main = do
-- >     stop <- newTVarIO False
-- >     S.run S.defaultServerConfig (readTVar stop >>= check) $ \conn -> do
-- >         strm <- acceptStream conn
-- >         recvStream strm 1024 >>= sendStream strm
-- >         closeStream strm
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

-- | Where to listen and how to run the connections.
data ServerConfig = ServerConfig
    { scAddresses :: [(HostName, ServiceName)]
    , scConfig :: Config
    , scStopGrace :: Int
    -- ^ Microseconds the connections get to finish once the server stops
    }

-- | 127.0.0.1, port 4433, 'defaultConfig' and 5 seconds to stop.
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
