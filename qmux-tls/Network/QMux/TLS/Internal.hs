{-# LANGUAGE ScopedTypeVariables #-}

module Network.QMux.TLS.Internal (
    Connection (..),
    getHandshakeMode,
    waitServerStoppingSTM,
    tlsByteStream,
    sessionOver,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.IORef
import Network.QMux
import Network.QMux.Socket.Run (setUserTimeout)
import Network.Socket
import qualified Network.TLS as TLS

import Network.QMux.TLS.Resumption

-- | A QMux connection over TLS.
data Connection = Connection
    { connSession :: Session
    , localSockAddr :: SockAddr
    -- ^ Our address
    , remoteSockAddr :: SockAddr
    -- ^ The peer's address
    , alpn :: ByteString
    -- ^ The application protocol negotiated (draft-ietf-quic-qmux-02 Sec 8.1)
    , connServerStopping :: STM ()
    , connResumption :: IORef ResumptionInfo
    -- ^ What this connection gives to resume the next one (clients)
    , connTLS :: TLS.Context
    }

instance HasSession Connection where
    toSession = connSession

-- | How the TLS handshake went: 'TLS.PreSharedKey' for a resumption,
--   'TLS.RTT0' when the server took the early data.  With early data, a
--   client knows only once the handshake is over under QMux.
getHandshakeMode :: Connection -> IO (Maybe TLS.HandshakeMode13)
getHandshakeMode conn =
    (>>= TLS.infoTLS13HandshakeMode) <$> TLS.contextGetInformation (connTLS conn)

-- | Returning once the server this connection belongs to is told to stop,
--   to finish what it is doing.  Never returns for a client.
waitServerStoppingSTM :: Connection -> STM ()
waitServerStoppingSTM = connServerStopping

-- | A TLS context as the byte stream under QMux, with our address and
--   the peer's.  The end of the peer's sending side is its close_notify,
--   and ours is our close_notify.
tlsByteStream :: TLS.Context -> (SockAddr, SockAddr) -> ByteStream
tlsByteStream ctx addrs =
    ByteStream
        { bsRecvWith = TLS.recvDataWith ctx
        , bsSendWith = \bss -> TLS.sendDataWith ctx (LBS.fromChunks bss)
        , bsShutdownWith = \giveUp ->
            TLS.byeWith ctx giveUp `E.catch` \(e :: E.SomeException) ->
                case E.fromException e of
                    Just (E.SomeAsyncException _) -> E.throwIO e
                    Nothing -> return ()
        , bsClose = TLS.contextClose ctx
        , bsSockAddrs = addrs
        }

-- | Running QMux over a TLS context whose handshake is done, closing the
--   context and its socket when done.
sessionOver
    :: Role
    -> Config
    -> STM ()
    -> Socket
    -> TLS.Context
    -> ByteString
    -> IORef ResumptionInfo
    -> (Connection -> IO a)
    -> IO a
sessionOver role conf stopping s ctx proto ref body = do
    setUserTimeout conf s
    local <- getSocketName s `E.onException` TLS.contextClose ctx
    remote <- getPeerName s `E.onException` TLS.contextClose ctx
    runSession role conf (tlsByteStream ctx (local, remote)) $ \sess ->
        body $ Connection sess local remote proto stopping ref ctx
