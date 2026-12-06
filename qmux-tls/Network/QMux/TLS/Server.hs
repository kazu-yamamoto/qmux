{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | QMux servers over TLS.
module Network.QMux.TLS.Server (
    ServerConfig (..),
    defaultServerConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import Network.QMux
import Network.QMux.Socket.Run (listenTCP, serveSockets)
import Network.QMux.TLS.Internal
import Network.Socket
import qualified Network.TLS as TLS

data ServerConfig = ServerConfig
    { scAddresses :: [(HostName, ServiceName)]
    , scCredentials :: TLS.Credentials
    , scALPN :: [ByteString] -> IO (Maybe ByteString)
    -- ^ Choosing the application protocol among those the client offers;
    --   'Nothing' refuses the client (draft-ietf-quic-qmux Sec 10.1)
    , scConfig :: Config
    , scStopGrace :: Int
    -- ^ Microseconds the connections get to finish once the server stops
    , scHandshakeTimeout :: Int
    -- ^ Microseconds for the TLS handshake; 0 or less for no limit
    }

defaultServerConfig :: ServerConfig
defaultServerConfig =
    ServerConfig
        { scAddresses = [("127.0.0.1", "443")]
        , scCredentials = mempty
        , scALPN = \_ -> return Nothing
        , scConfig = defaultConfig
        , scStopGrace = 5000000
        , scHandshakeTimeout = 10000000
        }

-- | Serving connections over TLS over TCP on the addresses until the
--   'STM' action succeeds.  The connections then get 'scStopGrace' to
--   finish, told by 'waitServerStoppingSTM'.
run :: ServerConfig -> STM () -> (Connection -> IO ()) -> IO ()
run sc stop server =
    E.bracket (mapM listenTCP $ scAddresses sc) (mapM_ close) $ \lsocks ->
        serveSockets (scStopGrace sc) stop lsocks $ connection sc server

-- | Serving connections over TLS on a listening socket of any family
--   until the 'STM' action succeeds.  The socket is the caller's to close.
runOn :: ServerConfig -> STM () -> Socket -> (Connection -> IO ()) -> IO ()
runOn sc stop lsock server =
    serveSockets (scStopGrace sc) stop [lsock] $ connection sc server

connection :: ServerConfig -> (Connection -> IO ()) -> STM () -> Socket -> IO ()
connection ServerConfig{..} server stopping s = do
    chosen <- newTVarIO Nothing
    ctx <- TLS.contextNew s (params chosen) `E.onException` close s
    proto <- handshake ctx chosen `E.onException` TLS.contextClose ctx
    sessionOver Server scConfig stopping s ctx proto server
  where
    params chosen =
        TLS.defaultParamsServer
            { TLS.serverShared =
                TLS.defaultShared{TLS.sharedCredentials = scCredentials}
            , TLS.serverHooks =
                TLS.defaultServerHooks
                    { TLS.onALPNClientSuggest = Just $ choose chosen
                    }
            }
    -- tls takes an empty answer for none.
    choose chosen protos = do
        mproto <- scALPN protos
        atomically $ writeTVar chosen mproto
        return $ maybe "" id mproto
    handshake ctx chosen = do
        late <-
            if scHandshakeTimeout > 0
                then registerDelay scHandshakeTimeout
                else newTVarIO False
        r <- TLS.handshakeWith ctx $ (readTVar late >>= check) `orElse` stopping
        case r of
            Left () -> E.throwIO $ ConnectionIsTimeout "TLS handshake"
            Right () -> do
                mproto <- readTVarIO chosen
                case mproto of
                    Just proto -> return proto
                    Nothing -> E.throwIO $ ConnectionIsClosed "no application protocol"
