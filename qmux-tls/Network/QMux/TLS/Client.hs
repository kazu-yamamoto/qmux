{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | QMux clients over TLS.
module Network.QMux.TLS.Client (
    ClientConfig (..),
    defaultClientConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import Data.X509.CertificateStore (CertificateStore, isEmptyCertificateStore)
import Network.QMux
import Network.QMux.Socket.Run (connectTCP)
import Network.QMux.TLS.Internal
import Network.Socket
import qualified Network.TLS as TLS
import System.X509 (getSystemCertificateStore)

data ClientConfig = ClientConfig
    { ccServerName :: HostName
    , ccPortName :: ServiceName
    , ccALPN :: [ByteString]
    -- ^ The application protocols to offer, one of which the server must
    --   take (draft-ietf-quic-qmux Sec 10.1)
    , ccValidate :: Bool
    -- ^ Whether to validate the server's certificate
    , ccCAStore :: CertificateStore
    -- ^ The certificates to validate with; empty for the system's
    , ccConfig :: Config
    , ccConnectTimeout :: Int
    -- ^ Microseconds to connect in; 0 or less for no limit
    , ccHandshakeTimeout :: Int
    -- ^ Microseconds for the TLS handshake; 0 or less for no limit
    }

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
        }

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
    ctx <- TLS.contextNew s (params caStore) `E.onException` close s
    proto <- handshake ctx `E.onException` TLS.contextClose ctx
    sessionOver Client ccConfig retry s ctx proto client
  where
    params caStore =
        (TLS.defaultParamsClient ccServerName "")
            { TLS.clientShared =
                TLS.defaultShared
                    { TLS.sharedCAStore = caStore
                    , TLS.sharedValidationCache =
                        if ccValidate
                            then TLS.sharedValidationCache TLS.defaultShared
                            else skipValidation
                    }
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
                mproto <- TLS.getNegotiatedProtocol ctx
                case mproto of
                    -- Sec 10.1: no application protocol, no connection.
                    Just proto | proto `elem` ccALPN -> return proto
                    _ -> E.throwIO $ ConnectionIsClosed "no application protocol"
