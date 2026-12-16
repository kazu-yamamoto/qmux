{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | QMux servers over TLS over TCP.  An echo server, taking the
--   application protocol its client in "Network.QMux.TLS.Client" offers:
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import Control.Concurrent.STM
-- > import Network.QMux.TLS
-- > import qualified Network.QMux.TLS.Server as S
-- > import Network.TLS (Credentials (..), credentialLoadX509)
-- >
-- > main :: IO ()
-- > main = do
-- >     Right cred <- credentialLoadX509 "servercert.pem" "serverkey.pem"
-- >     let sc =
-- >             S.defaultServerConfig
-- >                 { S.scAddresses = [("127.0.0.1", "4433")]
-- >                 , S.scCredentials = Credentials [cred]
-- >                 , S.scALPN = \protos ->
-- >                     return $
-- >                         if "echo-qx02" `elem` protos then Just "echo-qx02" else Nothing
-- >                 }
-- >     stop <- newTVarIO False
-- >     S.run sc (readTVar stop >>= check) $ \conn -> do
-- >         strm <- acceptStream conn
-- >         recvStream strm 1024 >>= sendStream strm
-- >         closeStream strm
module Network.QMux.TLS.Server (
    ServerConfig (..),
    defaultServerConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import Data.IORef
import Network.QMux
import Network.QMux.Socket.Run (listenTCP, serveSockets)
import Network.QMux.TLS.Internal
import Network.QMux.TLS.Resumption
import Network.Socket
import qualified Network.TLS as TLS

-- | Where to listen, how to make the TLS connections, and how to run
--   QMux over them.
data ServerConfig = ServerConfig
    { scAddresses :: [(HostName, ServiceName)]
    , scCredentials :: TLS.Credentials
    , scALPN :: [ByteString] -> IO (Maybe ByteString)
    -- ^ Choosing the application protocol among those the client offers;
    --   'Nothing' refuses the client (draft-ietf-quic-qmux-02 Sec 8.1)
    , scConfig :: Config
    , scStopGrace :: Int
    -- ^ Microseconds the connections get to finish once the server stops
    , scHandshakeTimeout :: Int
    -- ^ Microseconds for the TLS handshake; 0 or less for no limit
    , scSessionManager :: TLS.SessionManager
    -- ^ Keeping the sessions to resume, e.g. with tls-session-manager
    , scUse0RTT :: Bool
    -- ^ Whether to take early data on resumption (Sec 8.2); it can be
    --   replayed, so it is for applications which allow that
    }

-- | 127.0.0.1, port 443, no credentials or application protocol (set
--   'scCredentials' and 'scALPN'), no resumption and no 0-RTT.
defaultServerConfig :: ServerConfig
defaultServerConfig =
    ServerConfig
        { scAddresses = [("127.0.0.1", "443")]
        , scCredentials = mempty
        , scALPN = \_ -> return Nothing
        , scConfig = defaultConfig
        , scStopGrace = 5000000
        , scHandshakeTimeout = 10000000
        , scSessionManager = TLS.noSessionManager
        , scUse0RTT = False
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
    ref <- newIORef defaultResumptionInfo
    sessionOver Server scConfig Nothing stopping s ctx proto ref server
  where
    mine = confParameters scConfig
    params chosen =
        TLS.defaultParamsServer
            { TLS.serverShared =
                TLS.defaultShared
                    { TLS.sharedCredentials = scCredentials
                    , TLS.sharedSessionManager = manager
                    }
            , TLS.serverHooks =
                TLS.defaultServerHooks
                    { TLS.onALPNClientSuggest = Just $ choose chosen
                    , TLS.onAccept0RTT = return . accept0RTT
                    }
            , TLS.serverEarlyDataSize = if scUse0RTT then maxBound else 0
            }
    -- RFC 9000 Sec 7.4.1: what 0-RTT is held to is kept with the session,
    -- and 0-RTT is refused if the server now allows less.
    manager =
        scSessionManager
            { TLS.sessionEstablish = \sid sdata ->
                TLS.sessionEstablish scSessionManager sid $
                    sdata{TLS.sessionAppData = Just $ encodeTransportParameters mine}
            }
    accept0RTT sdata =
        case TLS.sessionAppData sdata
            >>= either (const Nothing) Just . decodeTransportParameters of
            Just old -> not $ lowers0RTTLimits old mine
            Nothing -> False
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
