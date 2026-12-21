{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module Network.QMux.TLS.Internal (
    Connection (..),
    getHandshakeMode,
    waitServerStoppingSTM,
    tlsByteStream,
    sessionOver,
    Replay,
    newReplay,
    earlyDataRejected,
) where

import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception qualified as E
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Network.QMux
import Network.QMux.Socket.Run (setUserTimeout)
import Network.Socket
import Network.TLS qualified as TLS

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

-- | What a client sending early data keeps of its writes until it knows
--   whether the server took them.  tls drops early data rejected and what
--   follows until we let it send again (no resend).
data Replay = Replay
    { rpLock :: MVar ()
    , rpCopy :: IORef (Maybe [ByteString])
    -- ^ The writes so far, the last first; 'Nothing' once known
    }

newReplay :: IO Replay
newReplay = Replay <$> newMVar () <*> newIORef (Just [])

-- | Once the server's parameters are in, so the client Finished is out:
--   whether the early data was rejected and is still to be dealt with.
--   Rejected, all that was written is re-sent as it was, which the server
--   cannot tell from the application sending it again
--   (draft-ietf-quic-qmux Sec 8.2), unless the server now allows less
--   than it was written under: then the streams are to be reset.  Under
--   another application protocol, nothing written makes sense: ended.
earlyDataRejected :: TLS.Context -> ByteString -> Replay -> Bool -> IO Bool
earlyDataRejected ctx proto Replay{..} lowered = do
    rejected <- atomically $ TLS.earlyDataRejectedSTM ctx
    withMVar rpLock $ \_ -> do
        mcopy <- atomicModifyIORef' rpCopy (Nothing,)
        case mcopy of
            Just written | rejected -> do
                mproto <- TLS.getNegotiatedProtocol ctx
                when (mproto /= Just proto) $ E.throwIO EarlyDataIsRejected
                if lowered
                    then return True
                    else do
                        TLS.allowSendAfterRejectedEarlyData ctx
                        TLS.sendData ctx (LBS.fromChunks $ reverse written)
                            `E.catch` \(e :: E.SomeException) ->
                                case E.fromException e of
                                    Just (E.SomeAsyncException _) -> E.throwIO e
                                    Nothing -> return ()
                        return False
            _ -> return False

-- | A TLS context as the byte stream under QMux, with our address and
--   the peer's.  The end of the peer's sending side is its close_notify,
--   and ours is our close_notify.
tlsByteStream
    :: Maybe Replay -> TLS.Context -> (SockAddr, SockAddr) -> ByteStream
tlsByteStream mreplay ctx addrs =
    ByteStream
        { bsRecvWith = TLS.recvDataWith ctx
        , bsSendWith = case mreplay of
            Nothing -> \bss -> TLS.sendDataWith ctx (LBS.fromChunks bss)
            Just Replay{..} -> \bss giveUp -> withMVar rpLock $ \_ -> do
                r <- TLS.sendDataWith ctx (LBS.fromChunks bss) giveUp
                case r of
                    Right () -> modifyIORef' rpCopy $ fmap (reverse bss ++)
                    Left _ -> return ()
                return r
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
    -> Maybe Replay
    -> STM ()
    -> Socket
    -> TLS.Context
    -> ByteString
    -> IORef ResumptionInfo
    -> (Connection -> IO a)
    -> IO a
sessionOver role conf mreplay stopping s ctx proto ref body = do
    setUserTimeout conf s
    local <- getSocketName s `E.onException` TLS.contextClose ctx
    remote <- getPeerName s `E.onException` TLS.contextClose ctx
    runSession role conf (tlsByteStream mreplay ctx (local, remote)) $ \sess ->
        body $ Connection sess local remote proto stopping ref ctx
