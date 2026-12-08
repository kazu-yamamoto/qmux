{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | QMux clients over TLS over TCP.  The application protocol is
--   agreed with ALPN (draft-ietf-quic-qmux-02 Sec 8.1):
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import Network.QMux.TLS
-- > import qualified Network.QMux.TLS.Client as C
-- >
-- > main :: IO ()
-- > main = C.run cc $ \conn -> do
-- >     strm <- stream conn
-- >     sendStream strm "hello"
-- >     shutdownStream strm
-- >     recvStream strm 1024 >>= print
-- >   where
-- >     cc =
-- >         C.defaultClientConfig
-- >             { C.ccServerName = "127.0.0.1"
-- >             , C.ccPortName = "4433"
-- >             , C.ccALPN = ["echo-qx02"]
-- >             , C.ccValidate = False
-- >             }
module Network.QMux.TLS.Client (
    ClientConfig (..),
    defaultClientConfig,
    run,
    runOn,

    -- * Resumption
    ResumptionInfo,
    defaultResumptionInfo,
    getResumptionInfo,
    isResumptionPossible,
    is0RTTPossible,
    encodeResumptionInfo,
    decodeResumptionInfo,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import Data.IORef
import Data.X509.CertificateStore (CertificateStore, isEmptyCertificateStore)
import Network.QMux
import Network.QMux.Socket.Run (connectTCP)
import Network.QMux.TLS.Internal
import Network.QMux.TLS.Resumption
import Network.Socket
import qualified Network.TLS as TLS
import System.X509 (getSystemCertificateStore)

-- | Where to connect, how to make the TLS connection, and how to run
--   QMux over it.
data ClientConfig = ClientConfig
    { ccServerName :: HostName
    , ccPortName :: ServiceName
    , ccALPN :: [ByteString]
    -- ^ The application protocols to offer, one of which the server must
    --   take (draft-ietf-quic-qmux-02 Sec 8.1)
    , ccValidate :: Bool
    -- ^ Whether to validate the server's certificate
    , ccCAStore :: CertificateStore
    -- ^ The certificates to validate with; empty for the system's
    , ccConfig :: Config
    , ccConnectTimeout :: Int
    -- ^ Microseconds to connect in; 0 or less for no limit
    , ccHandshakeTimeout :: Int
    -- ^ Microseconds for the TLS handshake; 0 or less for no limit
    , ccResumption :: ResumptionInfo
    -- ^ From an earlier connection by 'getResumptionInfo', to resume it
    , ccUse0RTT :: Bool
    -- ^ Whether to send early data when resuming (Sec 8.2); it can be
    --   replayed, so it is for what is safe to repeat
    }

-- | 127.0.0.1, port 443, no application protocol (set 'ccALPN'),
--   validation with the system's certificates, and no resumption.
defaultClientConfig :: ClientConfig
defaultClientConfig =
    ClientConfig
        { ccServerName = "127.0.0.1"
        , ccPortName = "443"
        , ccALPN = []
        , ccValidate = True
        , ccCAStore = mempty
        , ccConfig = defaultConfig
        , ccConnectTimeout = 10000000
        , ccHandshakeTimeout = 10000000
        , ccResumption = defaultResumptionInfo
        , ccUse0RTT = False
        }

-- | What the connection gives to resume the next one: the latest ticket
--   and the server's parameters.  Tickets come after the handshake, so
--   this is best taken when the connection is done.
getResumptionInfo :: Connection -> IO ResumptionInfo
getResumptionInfo = readIORef . connResumption

-- | Connecting to the server over TCP, making a TLS connection and running
--   the client on it.
run :: ClientConfig -> (Connection -> IO a) -> IO a
run cc client = do
    s <- connectTCP (ccServerName cc) (ccPortName cc) (ccConnectTimeout cc)
    runOn cc s client

-- | Making a TLS connection over a connected socket and running the client
--   on it.  The socket is closed when the client is done.
runOn :: ClientConfig -> Socket -> (Connection -> IO a) -> IO a
runOn ClientConfig{..} s client = do
    caStore <-
        if ccValidate && isEmptyCertificateStore ccCAStore
            then getSystemCertificateStore
            else return ccCAStore
    ref <- newIORef defaultResumptionInfo
    ctx <- TLS.contextNew s (params ref caStore) `E.onException` close s
    proto <- handshake ctx `E.onException` TLS.contextClose ctx
    let conf =
            ccConfig
                { confRemembered =
                    if use0RTT then resumptionParameters ccResumption else Nothing
                , confOnPeerParameters = \tp -> do
                    modifyIORef' ref $ \ri -> ri{resumptionParameters = Just tp}
                    confOnPeerParameters ccConfig tp
                }
    sessionOver Client conf retry s ctx proto ref client
  where
    use0RTT = ccUse0RTT && is0RTTPossible ccResumption
    -- Early data goes out with the protocol of the session resumed.
    earlyALPN = resumptionSession ccResumption >>= TLS.sessionALPN . snd
    params ref caStore =
        (TLS.defaultParamsClient ccServerName "")
            { TLS.clientShared =
                TLS.defaultShared
                    { TLS.sharedCAStore = caStore
                    , TLS.sharedValidationCache =
                        if ccValidate
                            then TLS.sharedValidationCache TLS.defaultShared
                            else skipValidation
                    , TLS.sharedSessionManager =
                        TLS.noSessionManager
                            { TLS.sessionEstablish = \sid sdata -> do
                                modifyIORef' ref $ \ri -> ri{resumptionSession = Just (sid, sdata)}
                                return Nothing
                            }
                    }
            , TLS.clientWantSessionResumeList =
                maybe [] (: []) $ resumptionSession ccResumption
            , TLS.clientUseEarlyData = use0RTT
            , TLS.clientHooks =
                TLS.defaultClientHooks
                    { TLS.onSuggestALPN = return $ Just ccALPN
                    }
            }
    skipValidation =
        TLS.ValidationCache
            (\_ _ _ -> return TLS.ValidationCachePass)
            (\_ _ _ -> return ())
    handshake ctx = do
        late <-
            if ccHandshakeTimeout > 0
                then registerDelay ccHandshakeTimeout
                else newTVarIO False
        r <- TLS.handshakeWith ctx (readTVar late >>= check)
        case r of
            Left () -> E.throwIO $ ConnectionIsTimeout "TLS handshake"
            Right () -> do
                -- With early data, the handshake goes on under QMux.
                mproto <-
                    if use0RTT then return earlyALPN else TLS.getNegotiatedProtocol ctx
                case mproto of
                    -- Sec 8.1: no application protocol, no connection.
                    Just proto | proto `elem` ccALPN -> return proto
                    _ -> E.throwIO $ ConnectionIsClosed "no application protocol"
